//! Runs the production targeted turn-wake handshake (`turn_wake_handshake.rs`)
//! under Loom. The host supplies only the inbox ticket vector and the parker
//! mutex/condvar; every order-sensitive atomic store, fence, load, and
//! locked drain comes directly from `runtime/hew-runtime/src/turn_wake_handshake.rs`.

use crate::models::{model, run};
use crate::turn_wake_handshake as handshake;
use loom::sync::atomic::{AtomicBool, Ordering};
use loom::sync::{Arc, Condvar, Mutex};

struct InboxState {
    tickets: Vec<u64>,
    open: bool,
}

struct TurnInbox {
    woken: Mutex<InboxState>,
    pending: AtomicBool,
}

impl TurnInbox {
    fn new() -> Self {
        Self {
            woken: Mutex::new(InboxState {
                tickets: Vec::new(),
                open: true,
            }),
            pending: AtomicBool::new(false),
        }
    }

    fn deliver(&self, ticket: u64, notify: impl FnOnce()) {
        let mut inbox = self.woken.lock().unwrap();
        if !inbox.open {
            return;
        }
        inbox.tickets.push(ticket);
        handshake::publish_and_notify(&self.pending, notify);
    }

    fn has_woken(&self) -> bool {
        handshake::has_pending(&self.pending)
    }

    fn take_woken_into(&self, out: &mut Vec<u64>) {
        out.clear();
        handshake::drain_pending_under_lock(&self.woken, &self.pending, |inbox| {
            std::mem::swap(&mut inbox.tickets, out);
        });
    }

    fn close(&self) {
        let mut inbox = self.woken.lock().unwrap();
        inbox.open = false;
        inbox.tickets.clear();
        self.pending.store(false, Ordering::Release);
    }
}

#[derive(Default)]
struct ParkerState {
    woken: bool,
    publishers_done: usize,
}

struct TurnParker {
    mutex: Mutex<ParkerState>,
    cond: Condvar,
    parked: AtomicBool,
}

impl TurnParker {
    fn new() -> Self {
        Self {
            mutex: Mutex::new(ParkerState::default()),
            cond: Condvar::new(),
            parked: AtomicBool::new(false),
        }
    }

    /// Mirrors `Parker::notify_one_if_parked` using the production check.
    fn notify_one_if_parked(&self) -> bool {
        if !handshake::should_notify_parker(&self.parked) {
            return false;
        }
        let mut state = self.mutex.lock().unwrap();
        if !self.parked.load(Ordering::Acquire) {
            return false;
        }
        self.parked.store(false, Ordering::Release);
        state.woken = true;
        drop(state);
        self.cond.notify_one();
        true
    }

    fn publisher_done(&self) {
        let mut state = self.mutex.lock().unwrap();
        state.publishers_done += 1;
        drop(state);
        self.cond.notify_all();
    }

    /// Mirrors `park_worker`, optionally exercising the `all_asleep` mutex
    /// drop-and-reacquire window. Returns `true` if work was seen in the final
    /// probe or a wake arrived, and `false` if all publishers finished while
    /// this worker stayed parked.
    fn park(&self, inbox: &TurnInbox, publishers: usize, exercise_all_asleep: bool) -> bool {
        let mut state = self.mutex.lock().unwrap();
        state.woken = false;
        handshake::mark_parked(&self.parked);
        if inbox.has_woken() {
            self.parked.store(false, Ordering::Release);
            return true;
        }
        if exercise_all_asleep {
            // `all_asleep` drops `parker.mutex` to run `program_end::all_idle()`,
            // then reacquires it and checks `parker.parked` before sleeping.
            drop(state);
            loom::thread::yield_now();
            state = self.mutex.lock().unwrap();
        }
        // Test-only `publishers_done` guard matches `worker_wake.rs`: it lets a
        // broken protocol exit so the assertion reports the lost wake instead
        // of hanging Loom.
        while self.parked.load(Ordering::Acquire) && state.publishers_done < publishers {
            state = self.cond.wait(state).unwrap();
        }
        let woken = state.woken || !self.parked.load(Ordering::Acquire);
        self.parked.store(false, Ordering::Release);
        woken
    }
}

/// One publisher delivers a ticket while the worker drains an empty inbox
/// and enters `park_worker`.
fn deliver_races_park() {
    let inbox = Arc::new(TurnInbox::new());
    let parker = Arc::new(TurnParker::new());

    let publisher = {
        let (inbox, parker) = (inbox.clone(), parker.clone());
        loom::thread::spawn(move || {
            inbox.deliver(1, || {
                let _ = parker.notify_one_if_parked();
            });
            parker.publisher_done();
        })
    };

    let mut drained = Vec::new();
    inbox.take_woken_into(&mut drained);
    if drained.is_empty() {
        let woke = parker.park(&inbox, 1, false);
        assert!(
            woke,
            "turn wake: parked worker missed ticket delivered during park"
        );
        inbox.take_woken_into(&mut drained);
    }

    publisher.join().unwrap();
    assert_eq!(
        drained,
        vec![1],
        "turn wake: worker did not receive delivered ticket"
    );
}

/// Worker drains ticket 1 (clearing `pending = false` under `woken`) and
/// proceeds to park while a publisher delivers ticket 2.
fn drain_races_second_deliver_then_park() {
    let inbox = Arc::new(TurnInbox::new());
    let parker = Arc::new(TurnParker::new());
    inbox.deliver(1, || {
        let _ = parker.notify_one_if_parked();
    });

    let publisher = {
        let (inbox, parker) = (inbox.clone(), parker.clone());
        loom::thread::spawn(move || {
            inbox.deliver(2, || {
                let _ = parker.notify_one_if_parked();
            });
            parker.publisher_done();
        })
    };

    let mut seen = Vec::new();
    let mut drained = Vec::new();
    inbox.take_woken_into(&mut drained);
    seen.extend_from_slice(&drained);
    if seen.len() < 2 {
        let woke = parker.park(&inbox, 1, false);
        assert!(
            woke,
            "turn wake: worker missed second ticket delivered during drain-to-park"
        );
        inbox.take_woken_into(&mut drained);
        seen.extend_from_slice(&drained);
    }

    publisher.join().unwrap();
    seen.sort_unstable();
    assert_eq!(
        seen,
        vec![1, 2],
        "turn wake: worker lost a ticket across drain and park"
    );
}

/// Two concurrent deliverers race against a parking/waking worker. The
/// first deliverer clears `parked = false` in `notify_one_if_parked`, so the
/// second may observe `parked == false` and skip notification; both tickets
/// must still be observed.
fn two_deliverers_race_park_and_wake() {
    let inbox = Arc::new(TurnInbox::new());
    let parker = Arc::new(TurnParker::new());

    let p1 = {
        let (inbox, parker) = (inbox.clone(), parker.clone());
        loom::thread::spawn(move || {
            inbox.deliver(1, || {
                let _ = parker.notify_one_if_parked();
            });
            parker.publisher_done();
        })
    };
    let p2 = {
        let (inbox, parker) = (inbox.clone(), parker.clone());
        loom::thread::spawn(move || {
            inbox.deliver(2, || {
                let _ = parker.notify_one_if_parked();
            });
            parker.publisher_done();
        })
    };

    let mut seen = Vec::new();
    let mut drained = Vec::new();
    while seen.len() < 2 {
        inbox.take_woken_into(&mut drained);
        seen.extend_from_slice(&drained);
        if seen.len() >= 2 {
            break;
        }
        let woke = parker.park(&inbox, 2, false);
        inbox.take_woken_into(&mut drained);
        seen.extend_from_slice(&drained);
        if seen.len() >= 2 {
            break;
        }
        assert!(
            woke,
            "turn wake: parked worker missed one of two concurrent deliveries"
        );
    }

    p1.join().unwrap();
    p2.join().unwrap();
    seen.sort_unstable();
    assert_eq!(
        seen,
        vec![1, 2],
        "turn wake: worker did not observe both concurrent tickets"
    );
}

/// Exercises `park_worker`'s `all_asleep` window, where `parker.mutex` is
/// dropped to run `all_idle()` and reacquired before waiting on `parked`.
fn all_asleep_drop_reacquire_race() {
    let inbox = Arc::new(TurnInbox::new());
    let parker = Arc::new(TurnParker::new());

    let publisher = {
        let (inbox, parker) = (inbox.clone(), parker.clone());
        loom::thread::spawn(move || {
            inbox.deliver(1, || {
                let _ = parker.notify_one_if_parked();
            });
            parker.publisher_done();
        })
    };

    let woke = parker.park(&inbox, 1, true);
    assert!(
        woke,
        "turn wake: ticket delivered across all_asleep drop/reacquire was stranded"
    );
    let mut drained = Vec::new();
    inbox.take_woken_into(&mut drained);

    publisher.join().unwrap();
    assert_eq!(
        drained,
        vec![1],
        "turn wake: worker missed ticket after all_asleep reacquire"
    );
}

/// Worker closes the inbox while a publisher races in `deliver`. Because
/// `deliver` notifies under `inbox.woken` and `close` takes `inbox.woken`,
/// `notify` can never run after `close` returns, and lock order stays strictly
/// `inbox.woken -> parker.mutex`.
fn close_races_deliver() {
    let inbox = Arc::new(TurnInbox::new());
    let parker = Arc::new(TurnParker::new());
    let closed = Arc::new(AtomicBool::new(false));

    // Mark parked so `deliver` exercises the `inbox.woken -> parker.mutex` lock
    // path whenever it runs before `close`.
    parker.parked.store(true, Ordering::Release);

    let publisher = {
        let (inbox, parker, closed) = (inbox.clone(), parker.clone(), closed.clone());
        loom::thread::spawn(move || {
            inbox.deliver(1, || {
                assert!(
                    !closed.load(Ordering::Acquire),
                    "turn wake: notify ran after inbox.close() returned"
                );
                let _ = parker.notify_one_if_parked();
            });
        })
    };

    inbox.close();
    closed.store(true, Ordering::Release);

    publisher.join().unwrap();
}

pub fn verify(selection: Option<&str>) {
    type Check = (&'static str, Option<usize>, fn());
    let checks: [Check; 5] = [
        ("deliver_races_park", None, deliver_races_park),
        (
            "drain_races_second_deliver_then_park",
            None,
            drain_races_second_deliver_then_park,
        ),
        (
            "two_deliverers_race_park_and_wake",
            Some(3),
            two_deliverers_race_park_and_wake,
        ),
        (
            "all_asleep_drop_reacquire_race",
            None,
            all_asleep_drop_reacquire_race,
        ),
        ("close_races_deliver", None, close_races_deliver),
    ];
    let models = checks.map(|(name, bound, check)| {
        model(name, move || {
            let mut builder = loom::model::Builder::new();
            builder.preemption_bound = bound;
            builder.check(check);
        })
    });
    run("turn wake", selection, models.into());
}
