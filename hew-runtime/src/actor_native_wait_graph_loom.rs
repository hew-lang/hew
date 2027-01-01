//! Loom models of the wait graph, compiled from the production slot and turn
//! sources against Loom's atomics.

mod sync {
    pub(super) use loom::hint::spin_loop;
    pub(super) use loom::sync::atomic::{
        fence, AtomicBool, AtomicI32, AtomicPtr, AtomicU64, AtomicU8, AtomicUsize, Ordering,
    };
    pub(super) use loom::sync::{Mutex, MutexGuard};
}

/// The models identify a reported wait, and resume nothing.
#[derive(Clone, Debug)]
struct OwnedWaker;
type TaskRoot = ();
// The graph never reads a continuation’s diagnostic stage.
type Delivery = ();

#[path = "actor_native_wait_graph_slot.rs"]
#[allow(dead_code, reason = "the models drive a subset of the slot")]
#[expect(
    clippy::duplicate_mod,
    reason = "the models compile the production slot again against Loom's atomics"
)]
mod slot;
#[path = "actor_native_wait_graph_turn.rs"]
#[allow(dead_code, reason = "the models drive a subset of the turn")]
#[expect(
    clippy::duplicate_mod,
    reason = "the models compile the production turn again against Loom's atomics"
)]
mod turn;

use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use loom::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use loom::sync::{Arc, Mutex};
use slot::{Wait, WaitSlot};
use turn::{refuted, ActorTurn, ClosedSet, Continuation, Report, TaskWait, Turns};

/// An id and token that agree, so a torn pair of them equals no actor.
fn actor(id: u64) -> ActorIncarnation {
    ActorIncarnation::from_parts(id, HewLocalPidId::for_actor_address(id))
}

fn on(target: ActorIncarnation) -> Wait<'static> {
    Wait {
        primary: Some(target),
        ..Wait::default()
    }
}

/// A slot registered on `target` and armed, ready for its pending poll.
fn armed(target: ActorIncarnation) -> (WaitSlot, u64) {
    let slot = WaitSlot::default();
    let seq = slot.install(&on(target));
    slot.prepare(seq);
    (slot, seq)
}

fn model(body: impl Fn() + Sync + Send + 'static) {
    let mut builder = loom::model::Builder::new();
    builder.preemption_bound = Some(3);
    builder.check(body);
}

/// The actors of one model, and the lock that serializes confirmations.
struct Graph {
    turns: Vec<(ActorIncarnation, ActorTurn)>,
    confirming: Mutex<()>,
}

impl Turns for Graph {
    fn with_turn<R>(&self, actor: ActorIncarnation, f: impl FnOnce(&ActorTurn) -> R) -> Option<R> {
        self.turns
            .iter()
            .find(|(owner, _)| *owner == actor)
            .map(|(_, turn)| f(turn))
    }
}

type Task = std::sync::Arc<TaskWait>;

impl Graph {
    /// Loom lets a `SeqCst` load return a cell's initial value after newer
    /// `SeqCst` stores, which no target does: every state word starts with a
    /// `SeqCst` store here.
    fn new(ids: &[u64]) -> Self {
        let turn = |id: &u64| {
            let turn = ActorTurn::default();
            turn.handler.disarm();
            (actor(*id), turn)
        };
        Self {
            turns: ids.iter().map(turn).collect(),
            confirming: Mutex::new(()),
        }
    }

    fn turn(&self, owner: ActorIncarnation) -> &ActorTurn {
        &self.turns.iter().find(|(id, _)| *id == owner).unwrap().1
    }

    /// Fork a task of `owner`'s turn, running.
    fn fork(&self, owner: ActorIncarnation) -> Task {
        let task = Task::default();
        task.slot.disarm();
        task.join(&self.turn(owner).share_tasks(owner));
        task
    }

    /// Park `owner`'s handler on `wait` without checking for a cycle.
    fn park_handler(&self, owner: ActorIncarnation, wait: &Wait<'_>) -> bool {
        let handler = &self.turn(owner).handler;
        let seq = handler.install(wait);
        handler.prepare(seq);
        handler.try_mark_pending(seq)
    }

    /// Park `task` likewise. The turn's owner when that left it all parked.
    fn park_task(task: &Task, wait: &Wait<'_>) -> Option<ActorIncarnation> {
        let seq = task.slot.install(wait);
        task.slot.prepare(seq);
        task.try_mark_pending(seq)
    }

    /// The check of an operation that can fault, as the production edge runs
    /// it: whether `own` claimed a cycle through `start`.
    fn claims(&self, start: ActorIncarnation, own: &Continuation) -> bool {
        ClosedSet::from(start, self).is_some() && self.confirms(start, own)
    }

    /// The second walk of that check, which alone decides a fault.
    fn confirms(&self, start: ActorIncarnation, own: &Continuation) -> bool {
        let _confirming = self.confirming.lock().unwrap();
        ClosedSet::from(start, self).is_some_and(|set| set.confirm(self, Some(own)))
    }

    /// The check of a step that cannot fault: the wait it would report at.
    fn reports(&self, start: ActorIncarnation) -> Option<Report> {
        if refuted(start, self) {
            return None;
        }
        ClosedSet::from(start, self)?;
        let _confirming = self.confirming.lock().unwrap();
        let set = ClosedSet::from(start, self)?;
        set.confirm(self, None).then(|| set.reportable(self))?
    }
}

/// Two actors closing a cycle at once: at least one sees the other pending.
#[test]
fn loom_concurrent_cycle_is_seen_by_one_member() {
    model(|| {
        let (a, a_seq) = armed(actor(20));
        let (b, b_seq) = armed(actor(10));
        let (a, b) = (Arc::new(a), Arc::new(b));
        let (a2, b2) = (a.clone(), b.clone());
        let other = loom::thread::spawn(move || {
            assert!(b2.try_mark_pending(b_seq));
            a2.is_pending()
        });
        assert!(a.try_mark_pending(a_seq));
        let a_saw_b = b.is_pending();
        let b_saw_a = other.join().unwrap();
        assert!(a_saw_b || b_saw_a, "both members missed the cycle");
    });
}

/// A wake that satisfies the predicate never leaves its wait pending.
#[test]
fn loom_wake_never_leaves_a_satisfied_wait_pending() {
    model(|| {
        let slot = WaitSlot::default();
        let seq = slot.install(&on(actor(10)));
        let slot = Arc::new(slot);
        let ready = Arc::new(AtomicBool::new(false));
        let (waker_slot, waker_ready) = (slot.clone(), ready.clone());
        let waker = loom::thread::spawn(move || {
            waker_ready.store(true, Ordering::Release);
            waker_slot.disarm();
        });
        slot.prepare(seq);
        let pending = !ready.load(Ordering::Acquire) && slot.try_mark_pending(seq);
        waker.join().unwrap();
        assert!(
            !pending || !slot.is_pending(),
            "a satisfied wait stayed pending"
        );
    });
}

/// A walk that reads a slot while its owner registers a new wait sees one
/// registration's target or none, never a mix of two.
#[test]
fn loom_snapshot_never_reads_a_torn_registration() {
    model(|| {
        let (slot, first) = armed(actor(10));
        assert!(slot.try_mark_pending(first));
        let slot = Arc::new(slot);
        let owner = slot.clone();
        let next = loom::thread::spawn(move || {
            let second = owner.install(&on(actor(20)));
            owner.prepare(second);
            assert!(owner.try_mark_pending(second));
            second
        });
        let read = slot.snapshot_if_pending();
        let second = next.join().unwrap();
        if let Some(node) = read {
            let expected = if node.seq == first {
                actor(10)
            } else {
                assert_eq!(node.seq, second);
                actor(20)
            };
            assert_eq!(node.primary_target, Some(expected), "torn registration");
        }
    });
}

/// A wake and re-pend between a walk's read and its validation refutes the
/// read, although the slot is pending again under the same registration.
#[test]
fn loom_re_pend_after_a_read_is_not_pending_throughout() {
    model(|| {
        let (slot, seq) = armed(actor(10));
        assert!(slot.try_mark_pending(seq));
        let slot = Arc::new(slot);
        let read = Arc::new(AtomicBool::new(false));
        let (owner, owner_read) = (slot.clone(), read.clone());
        let repend = loom::thread::spawn(move || {
            while !owner_read.load(Ordering::Acquire) {
                loom::thread::yield_now();
            }
            assert!(owner.disarm());
            owner.prepare(seq);
            assert!(owner.try_mark_pending(seq));
        });
        let node = slot.snapshot_if_pending().expect("pending");
        read.store(true, Ordering::Release);
        repend.join().unwrap();
        assert!(slot.is_pending());
        assert!(!slot.pending_since(&node), "a re-pend hid the wake");
        assert!(!slot.claim_pending(&node), "a stale read claimed the wait");
    });
}

/// A cycle claim and a wake racing on one pending wait: exactly one wins.
#[test]
fn loom_claim_and_wake_have_one_winner() {
    model(|| {
        let (slot, seq) = armed(actor(10));
        assert!(slot.try_mark_pending(seq));
        let node = slot.snapshot_if_pending().expect("pending");
        let slot = Arc::new(slot);
        let waker_slot = slot.clone();
        let waker = loom::thread::spawn(move || waker_slot.disarm());
        let claimed = slot.claim_pending(&node);
        let woke = waker.join().unwrap();
        assert!(claimed != woke, "claimed {claimed}, woke {woke}");
        assert!(!slot.is_pending());
    });
}

/// Three actors closing a ring at once: exactly one reports it.
#[test]
fn loom_a_ring_of_three_is_claimed_by_one_member() {
    model(|| {
        let ring = [actor(10), actor(20), actor(30)];
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        let close = move |graph: &Graph, index: usize| {
            let own = ring[index];
            graph.park_handler(own, &on(ring[(index + 1) % 3]))
                && graph.claims(own, &Continuation::Handler(own))
        };
        let others: Vec<_> = [1, 2]
            .into_iter()
            .map(|index| {
                let graph = graph.clone();
                loom::thread::spawn(move || close(&graph, index))
            })
            .collect();
        let claims = usize::from(close(&graph, 0))
            + others
                .into_iter()
                .map(|other| usize::from(other.join().unwrap()))
                .sum::<usize>();
        assert_eq!(claims, 1);
    });
}

/// `a`'s handler awaits its task, which asks `b`, which asks `a`: whichever of
/// the three pends last, at least one reports the cycle.
#[test]
fn loom_a_cycle_through_a_task_is_reported_by_its_last_step() {
    model(|| {
        let (a, b) = (actor(10), actor(20));
        let graph = Arc::new(Graph::new(&[10, 20]));
        let task = graph.fork(a);
        let asking = {
            let (graph, task) = (graph.clone(), task.clone());
            loom::thread::spawn(move || {
                Graph::park_task(&task, &on(b))
                    .is_some_and(|owner| graph.claims(owner, &Continuation::Task(task.clone())))
            })
        };
        let calling_back = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                graph.park_handler(b, &on(a)) && graph.claims(b, &Continuation::Handler(b))
            })
        };
        assert!(graph.park_handler(a, &Wait::default()));
        let reported = graph.reports(a).is_some();
        let claims =
            usize::from(asking.join().unwrap()) + usize::from(calling_back.join().unwrap());
        assert!(reported || claims > 0, "every member missed the cycle");
        assert!(claims <= 1, "two members claimed one cycle");
    });
}

/// `a` forked a call to `b`, which calls back, and a second task. The cycle
/// closes when the second task ends and the handler awaits the first, in
/// either order: one of the two steps reports it, at the call to `b`.
#[test]
fn loom_a_dependency_set_that_shrinks_into_a_cycle_is_reported() {
    model(|| {
        let (a, b) = (actor(10), actor(20));
        let graph = Arc::new(Graph::new(&[10, 20]));
        let (looped, other) = (graph.fork(a), graph.fork(a));
        assert_eq!(Graph::park_task(&looped, &on(b)), None, "`other` runs");
        assert!(graph.park_handler(b, &on(a)));
        let ending = {
            let graph = graph.clone();
            loom::thread::spawn(move || other.leave().and_then(|owner| graph.reports(owner)))
        };
        assert!(graph.park_handler(a, &Wait::default()));
        let reports: Vec<_> = [graph.reports(a), ending.join().unwrap()]
            .into_iter()
            .flatten()
            .collect();
        assert!(!reports.is_empty(), "both steps missed the cycle");
        for report in reports {
            assert!(matches!(report, Report::Task(task) if Task::ptr_eq(&task, &looped)));
        }
    });
}

/// `b` answered `a`'s task and then calls back into `a`: the answered call is
/// no longer awaited, however far its task has run since.
#[test]
fn loom_an_answered_task_waits_on_nothing() {
    model(|| {
        let (a, b) = (actor(10), actor(20));
        let graph = Arc::new(Graph::new(&[10, 20]));
        let task = graph.fork(a);
        assert_eq!(Graph::park_task(&task, &on(b)), Some(a));
        assert!(graph.park_handler(a, &Wait::default()));
        task.wake();
        let resumed = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                // The task ends: it wakes the handler that awaits it first.
                graph.turn(a).handler.disarm();
                let left = task.leave();
                left.and_then(|owner| graph.reports(owner)).is_some()
            })
        };
        assert!(graph.park_handler(b, &on(a)));
        assert!(
            !graph.confirms(b, &Continuation::Handler(b)),
            "an answered call closed a cycle"
        );
        assert!(!resumed.join().unwrap());
    });
}

/// `z` asks `x`, which asked `y`. `y` answers `x` and then asks `z`: `x` runs
/// from before `y` waits, however the walk of `z` falls between the two.
#[test]
fn loom_a_handler_woken_during_a_walk_is_in_no_cycle() {
    model(|| {
        let (x, y, z) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        assert!(graph.park_handler(x, &on(y)));
        let answering = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                graph.turn(x).handler.disarm();
                graph.park_handler(y, &on(z)) && graph.confirms(y, &Continuation::Handler(y))
            })
        };
        assert!(graph.park_handler(z, &on(x)));
        assert!(!graph.confirms(z, &Continuation::Handler(z)));
        assert!(!answering.join().unwrap());
    });
}

/// The same, where a task of `x` asked `y` and its handler still awaits it.
#[test]
fn loom_a_task_woken_during_a_walk_is_in_no_cycle() {
    model(|| {
        let (x, y, z) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        let task = graph.fork(x);
        assert_eq!(Graph::park_task(&task, &on(y)), Some(x));
        assert!(graph.park_handler(x, &Wait::default()));
        let answering = {
            let (graph, task) = (graph.clone(), task.clone());
            loom::thread::spawn(move || {
                task.wake();
                graph.park_handler(y, &on(z)) && graph.confirms(y, &Continuation::Handler(y))
            })
        };
        assert!(graph.park_handler(z, &on(x)));
        assert!(!graph.confirms(z, &Continuation::Handler(z)));
        assert!(!answering.join().unwrap());
        task.leave();
    });
}

/// A task of `a` is answered, forks another and asks `b`, which asks `a`: one
/// of the two tasks runs at every instant after the first waited outside the
/// cycle.
#[test]
fn loom_a_turn_that_forks_during_a_walk_is_not_stuck() {
    model(|| {
        let (a, b, elsewhere) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20]));
        let first = graph.fork(a);
        assert_eq!(Graph::park_task(&first, &on(elsewhere)), Some(a));
        assert!(graph.park_handler(a, &Wait::default()));
        let forking = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                first.wake();
                let second = graph.fork(a);
                assert_eq!(Graph::park_task(&first, &on(b)), None, "`second` runs");
                second
            })
        };
        assert!(graph.park_handler(b, &on(a)));
        assert!(
            !graph.confirms(b, &Continuation::Handler(b)),
            "a running task was read as parked"
        );
        drop(forking.join().unwrap());
    });
}

/// A frozen task of `a` that asked `b` moves to `c`'s turn while `b`, which
/// asks `a`, reads the tasks of `a`: another task of `a`, which waited outside
/// the cycle until then, runs and stays one of them.
#[test]
fn loom_a_task_that_moves_during_a_walk_hides_none_that_runs() {
    model(|| {
        let (a, b, c) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        let moving = graph.fork(a);
        let running = graph.fork(a);
        assert_eq!(Graph::park_task(&moving, &on(b)), None);
        assert_eq!(Graph::park_task(&running, &on(c)), Some(a));
        assert!(graph.park_handler(a, &Wait::default()));
        let resuming = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                running.wake();
                let next = graph.turn(c).share_tasks(c);
                assert_eq!(moving.rehome(Some(&next)), None, "`running` runs");
                (running, moving)
            })
        };
        assert!(graph.park_handler(b, &on(a)));
        assert!(
            !graph.confirms(b, &Continuation::Handler(b)),
            "a running task was not read"
        );
        drop(resuming.join().unwrap());
    });
}

/// An unrelated actor that waits on the cycle, and stops waiting, while its
/// members confirm it hides nothing.
#[test]
fn loom_a_bystander_wait_never_hides_a_cycle() {
    model(|| {
        let (a, b, c) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        let calling_back = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                graph.park_handler(b, &on(a)) && graph.claims(b, &Continuation::Handler(b))
            })
        };
        let bystander = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                assert!(graph.park_handler(c, &on(a)));
                graph.turn(c).handler.disarm();
            })
        };
        assert!(graph.park_handler(a, &on(b)));
        let claimed = graph.claims(a, &Continuation::Handler(a));
        let other = calling_back.join().unwrap();
        bystander.join().unwrap();
        assert!(claimed != other, "claimed by a {claimed}, by b {other}");
    });
}

/// Two wakes of one parked task, which runs after the first that it sees: the
/// turn counts it as running once, and as gone once it has left.
#[test]
fn loom_two_wakes_count_one_running_task() {
    model(|| {
        let a = actor(10);
        let graph = Arc::new(Graph::new(&[10]));
        let task = graph.fork(a);
        assert_eq!(Graph::park_task(&task, &on(actor(20))), Some(a));
        let ready = Arc::new(AtomicUsize::new(0));
        let wakers: Vec<_> = (0..2)
            .map(|_| {
                let (task, ready) = (task.clone(), ready.clone());
                loom::thread::spawn(move || {
                    task.wake();
                    ready.fetch_add(1, Ordering::Release);
                })
            })
            .collect();
        while ready.load(Ordering::Acquire) == 0 {
            loom::thread::yield_now();
        }
        assert_eq!(task.leave(), Some(a), "the only task left its turn");
        for waker in wakers {
            waker.join().unwrap();
        }
        // The turn's count is exact again: a new task parks as its last.
        let next = graph.fork(a);
        assert_eq!(Graph::park_task(&next, &on(actor(20))), Some(a));
        next.wake();
        next.leave();
    });
}

/// A cycle claim of a task's wait and its wake have one winner, and the task
/// runs either way.
#[test]
fn loom_a_task_claim_and_wake_have_one_winner() {
    model(|| {
        let (a, b) = (actor(10), actor(20));
        let graph = Arc::new(Graph::new(&[10, 20]));
        let task = graph.fork(a);
        assert!(graph.park_handler(a, &Wait::default()));
        assert!(graph.park_handler(b, &on(a)));
        assert_eq!(Graph::park_task(&task, &on(b)), Some(a));
        let waker = {
            let task = task.clone();
            loom::thread::spawn(move || task.wake())
        };
        let _ = graph.claims(a, &Continuation::Task(task.clone()));
        waker.join().unwrap();
        assert!(!task.slot.is_pending());
        assert!(
            ClosedSet::from(b, &*graph).is_none(),
            "a running task was left counted as parked"
        );
        assert_eq!(task.leave(), Some(a));
    });
}

/// The lock-guarded part of a wait signal in an ordinary function, as
/// `turn_poll_wait.rs` keeps it: whether a wake arrived, and whether the
/// signal holds the task's record while the task parks there.
struct StackfulSignal {
    state: Mutex<(bool, bool)>,
    task: Arc<TaskWait>,
}

impl StackfulSignal {
    fn new(task: &Arc<TaskWait>) -> Arc<Self> {
        Arc::new(Self {
            state: Mutex::new((false, false)),
            task: task.clone(),
        })
    }

    fn wake(&self) {
        let mut state = self.state.lock().unwrap();
        if state.1 {
            self.task.set_stackful_wait(false);
        }
        state.0 = true;
    }

    fn begin_park(&self) -> bool {
        let mut state = self.state.lock().unwrap();
        if std::mem::take(&mut state.0) {
            return false;
        }
        self.task.set_stackful_wait(true);
        state.1 = true;
        true
    }

    fn take_wake(&self) -> bool {
        let mut state = self.state.lock().unwrap();
        if std::mem::take(&mut state.1) {
            self.task.set_stackful_wait(false);
        }
        std::mem::take(&mut state.0)
    }

    fn woken(&self) -> bool {
        self.state.lock().unwrap().0
    }

    /// Park until a wake, as `hew_stackful_wait` does.
    fn wait(&self) {
        if self.begin_park() {
            while !self.woken() {
                loom::thread::yield_now();
            }
        }
        self.take_wake();
    }
}

/// A census that sees a wait woken never counts its task as waiting, and the
/// task that resumes is not left counted.
#[test]
fn loom_a_woken_stackful_wait_is_not_counted() {
    model(|| {
        let task = Arc::new(TaskWait::default());
        let signal = StackfulSignal::new(&task);
        let waker = {
            let signal = signal.clone();
            loom::thread::spawn(move || signal.wake())
        };
        let census = {
            let (signal, task) = (signal.clone(), task.clone());
            loom::thread::spawn(move || {
                let woken = signal.woken();
                assert!(
                    !(woken && task.stackful_waiting()),
                    "a woken task was counted as waiting"
                );
            })
        };
        signal.wait();
        waker.join().unwrap();
        census.join().unwrap();
        assert!(!task.stackful_waiting(), "a resumed task was left waiting");
    });
}

/// A second, late wake of a wait the task has left while it parks on its
/// next one: the census still counts the task as waiting. The resumed task
/// takes its record back from the finished signal, so only the signal it
/// parks on now can clear the task's wait.
#[test]
fn loom_a_late_wake_of_a_finished_wait_keeps_the_next_wait_counted() {
    model(|| {
        let task = Arc::new(TaskWait::default());
        let first = StackfulSignal::new(&task);
        let next = StackfulSignal::new(&task);
        let wakers: Vec<_> = (0..2)
            .map(|_| {
                let first = first.clone();
                loom::thread::spawn(move || first.wake())
            })
            .collect();
        first.wait();
        // The next wait parks and nothing wakes it in this model.
        assert!(next.begin_park());
        for waker in wakers {
            waker.join().unwrap();
        }
        assert!(
            task.stackful_waiting(),
            "a task parked on its next wait was read as running"
        );
    });
}

/// Transitioning a wait slot from an inline single edge to a multi-edge
/// `select` (overflowing into `extra`) and back to an inline single edge under
/// concurrent reads never exposes a torn target set.
#[test]
fn loom_inline_single_edge_to_multi_edge_select_and_back() {
    model(|| {
        let slot = Arc::new(WaitSlot::default());
        let first = slot.install_prepared(&on(actor(10)));
        assert!(slot.try_mark_pending(first));
        let owner = slot.clone();
        let writer = loom::thread::spawn(move || {
            let extra = [actor(20), actor(30)];
            let select = Wait {
                primary: Some(actor(10)),
                extra: &extra,
                ..Wait::default()
            };
            let multi = owner.install_prepared(&select);
            assert!(owner.try_mark_pending(multi));
            assert!(owner.retire(multi));
            let single = owner.install_prepared(&on(actor(40)));
            assert!(owner.try_mark_pending(single));
            (multi, single)
        });
        let read = slot.snapshot_if_pending();
        let (multi, single) = writer.join().unwrap();
        if let Some(node) = read {
            let targets = node.targets();
            if node.seq == first {
                assert_eq!(targets, [actor(10)], "torn initial single edge");
            } else if node.seq == multi {
                assert_eq!(
                    targets,
                    [actor(10), actor(20), actor(30)],
                    "torn multi-edge select"
                );
            } else {
                assert_eq!(node.seq, single);
                assert_eq!(targets, [actor(40)], "torn returned single edge");
            }
        }
    });
}

/// A two-actor cycle stays on the inline single-edge walk, while a multi-edge
/// `select` overflows to the set and still closes only when every alternative
/// waits inside the cycle.
#[test]
fn loom_inline_single_edge_and_multi_edge_set_overflow_in_cycle_walk() {
    model(|| {
        let (a, b, c) = (actor(10), actor(20), actor(30));
        let graph = Arc::new(Graph::new(&[10, 20, 30]));
        let extra = [c];
        let a_waits = Wait {
            primary: Some(b),
            extra: &extra,
            ..Wait::default()
        };
        assert!(graph.park_handler(a, &a_waits));
        let b_closes = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                graph.park_handler(b, &on(a)) && graph.claims(b, &Continuation::Handler(b))
            })
        };
        let c_closes = {
            let graph = graph.clone();
            loom::thread::spawn(move || {
                graph.park_handler(c, &on(a)) && graph.claims(c, &Continuation::Handler(c))
            })
        };
        let claims = usize::from(b_closes.join().unwrap()) + usize::from(c_closes.join().unwrap());
        assert_eq!(claims, 1, "multi-edge select cycle must be claimed once");
    });
}

/// A handler stackful wait without a per-edge waker in `WaitSlot::extra` is
/// woken by `TurnRecord::wake_for_cycle_report` whether the report arrives
/// before or after `mark_waiting(Some(signal))`.
#[test]
fn loom_cycle_report_wakes_stackful_handler_before_or_after_park() {
    struct HandlerWaitRecord {
        waiting: Mutex<Option<Arc<AtomicBool>>>,
        cycle_wake_pending: loom::sync::atomic::AtomicBool,
    }
    model(|| {
        let record = Arc::new(HandlerWaitRecord {
            waiting: Mutex::new(None),
            cycle_wake_pending: loom::sync::atomic::AtomicBool::new(false),
        });
        let signal = Arc::new(AtomicBool::new(false));
        let reporter = {
            let record = record.clone();
            loom::thread::spawn(move || {
                let target = {
                    let waiting = record.waiting.lock().unwrap();
                    if let Some(sig) = waiting.as_ref() {
                        Some(sig.clone())
                    } else {
                        record.cycle_wake_pending.store(true, Ordering::Release);
                        None
                    }
                };
                if let Some(sig) = target {
                    sig.store(true, Ordering::Release);
                }
            })
        };
        let wake_now = {
            let mut waiting = record.waiting.lock().unwrap();
            let pending = record.cycle_wake_pending.swap(false, Ordering::AcqRel);
            *waiting = Some(signal.clone());
            pending
        };
        if wake_now {
            signal.store(true, Ordering::Release);
        }
        reporter.join().unwrap();
        assert!(
            signal.load(Ordering::Acquire),
            "cycle report lost its wake before mark_waiting"
        );
    });
}
