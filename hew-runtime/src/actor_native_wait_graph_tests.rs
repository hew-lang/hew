//! The wait graph over live actors, polled one continuation at a time.

use super::*;
use crate::execution_context::{set_current_context, HewExecutionContext};
use crate::scheduler::NoWorkerSchedulerForTest;
use crate::test_actor::TrackedTestActor;
use crate::wake::blocking::Readiness;
use std::cell::RefCell;

const ASK: i32 = 0;
const SELECT: i32 = 3;

/// Live owners: the wait graph reads only tracked incarnations.
struct Actors {
    tracked: Vec<TrackedTestActor>,
    scheduler: NoWorkerSchedulerForTest,
    _runtime: crate::RuntimeTestGuard,
}

impl Actors {
    fn install(count: usize) -> Self {
        let runtime = crate::runtime_test_guard();
        let scheduler = NoWorkerSchedulerForTest::install();
        Self {
            tracked: (0..count)
                .map(|_| TrackedTestActor::install_parked())
                .collect(),
            scheduler,
            _runtime: runtime,
        }
    }

    fn incarnation(&self, index: usize) -> ActorIncarnation {
        self.tracked[index].incarnation()
    }

    /// The handler of one actor's turn.
    fn handler(&self, index: usize) -> Poller {
        Poller::new(
            HewExecutionContext {
                actor: self.tracked[index].ptr(),
                ..HewExecutionContext::default()
            },
            None,
        )
    }

    /// The handler of one actor's turn, waiting in an ordinary function: its
    /// wait state is a stack wait's, which only its own waker resumes.
    fn stack_handler(&self, index: usize) -> Poller {
        let mut poller = self.handler(index);
        // SAFETY: the fixture owns the state it replaces; the new one retains
        // the descriptor of the same readiness.
        unsafe {
            crate::coro_state::hew_coro_state_free(poller.state);
            let (woken, waker) = Readiness::new();
            poller.state =
                crate::coro_state::wait_child(ptr::null(), waker.descriptor(), false, true);
            poller.woken = woken;
        }
        poller
    }

    /// A running task of one actor's turn.
    fn fork(&self, index: usize) -> Poller {
        let task = fork(self.incarnation(index));
        let poller = Poller::new(
            HewExecutionContext {
                task_wait: Arc::as_ptr(&task),
                ..HewExecutionContext::default()
            },
            Some(task),
        );
        // No executor drives these tasks: their waits register the waker that
        // a report resumes them with, as a producer's do.
        // SAFETY: the fixture exclusively owns the new state.
        unsafe { (*poller.state).execution_mut().resumed_by_operation = true };
        poller
    }
}

/// An incarnation that `actor`'s identity slot no longer holds.
fn retired(actor: ActorIncarnation) -> ActorIncarnation {
    ActorIncarnation::from_parts(
        live_actors::never_issued_actor_id_for_test(actor.actor_id()),
        actor.token(),
    )
}

/// One continuation with an invocation of its own, polled on this thread.
struct Poller {
    context: Box<HewExecutionContext>,
    state: *mut HewCoroState,
    /// Set by a wake of the invocation's operations.
    woken: Arc<Readiness>,
    task: Option<Arc<TaskWait>>,
}

impl Poller {
    fn new(context: HewExecutionContext, task: Option<Arc<TaskWait>>) -> Self {
        let (woken, waker) = Readiness::new();
        Self {
            context: Box::new(context),
            // SAFETY: the new state retains the descriptor it is given.
            state: unsafe {
                crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut())
            },
            woken,
            task,
        }
    }

    fn task(&self) -> &TaskWait {
        self.task.as_ref().expect("a task")
    }

    fn run<R>(&self, poll: impl FnOnce() -> R) -> R {
        let context = ptr::from_ref(&*self.context).cast_mut();
        let previous = set_current_context(context);
        let result = poll();
        assert!(ptr::eq(set_current_context(previous), context));
        result
    }

    fn prepare(&self, edge: &mut Edge) {
        // SAFETY: the fixture exclusively drives this live operation.
        self.run(|| unsafe { hew_actor_wait_edge_prepare(edge.0, self.state) });
    }

    fn pending(&self, edge: &Edge) -> i32 {
        // SAFETY: the fixture exclusively drives this live operation.
        self.run(|| unsafe { hew_actor_wait_edge_pending(edge.0) })
    }

    /// Poll a wait that is still pending: whether it closed a cycle.
    fn pend(&self, edge: &mut Edge) -> bool {
        self.prepare(edge);
        self.pending(edge) != 0
    }

    /// Park on tasks of the turn.
    fn await_tasks(&self) {
        // SAFETY: this poller's state is live.
        self.run(|| unsafe {
            let seq = hew_actor_turn_wait_prepare(self.state);
            hew_actor_turn_wait_pending(self.state, seq);
        });
    }

    /// End a running task, which wakes its observers first.
    fn finish(&self, observer: Option<ActorIncarnation>) {
        if let Some(observer) = observer {
            ready(observer);
        }
        finish(self.task());
    }
}

impl Drop for Poller {
    fn drop(&mut self) {
        // SAFETY: the fixture owns the state, and its edges are freed.
        unsafe { crate::coro_state::hew_coro_state_free(self.state) };
    }
}

/// One operation's wait.
struct Edge(*mut HewActorWaitEdge);

impl Edge {
    fn new(operation: i32, targets: &[ActorIncarnation]) -> Self {
        let mut targets = targets.iter().copied();
        Self(HewActorWaitEdge::alloc(
            targets.next(),
            targets.collect(),
            operation,
        ))
    }

    fn ask(target: ActorIncarnation) -> Self {
        Self::new(ASK, &[target])
    }

    fn diagnostic(&self) -> Option<&str> {
        // SAFETY: the edge is live.
        unsafe { (*self.0).diagnostic.as_deref() }
    }
}

impl Drop for Edge {
    fn drop(&mut self) {
        // SAFETY: this fixture owns the edge.
        unsafe { hew_actor_wait_edge_free(self.0) };
    }
}

/// Live turns that run `hook` once, before `actor`'s turn is first read.
struct Hooked<F> {
    actor: ActorIncarnation,
    hook: RefCell<Option<F>>,
}

impl<F: FnOnce()> Turns for Hooked<F> {
    fn with_turn<R>(&self, actor: ActorIncarnation, f: impl FnOnce(&ActorTurn) -> R) -> Option<R> {
        if actor == self.actor {
            if let Some(hook) = self.hook.take() {
                hook();
            }
        }
        LiveTurns.with_turn(actor, f)
    }
}

fn confirm_with(
    edge: &Edge,
    owner: ActorIncarnation,
    at: ActorIncarnation,
    hook: impl FnOnce(),
) -> i32 {
    // SAFETY: the fixture drives this live edge.
    unsafe { &mut *edge.0 }.confirm(
        owner,
        &Hooked {
            actor: at,
            hook: RefCell::new(Some(hook)),
        },
    )
}

#[test]
fn select_requires_every_alternative_to_close_the_actor_knot() {
    let actors = Actors::install(3);
    let [a, b, c] = [0, 1, 2].map(|index| actors.incarnation(index));
    for escaping in [false, true] {
        let [selecting, first, second] = [0, 1, 2].map(|index| actors.handler(index));
        let mut select = Edge::new(SELECT, &[b, c]);
        let mut first_asks = Edge::ask(a);
        let mut second_asks = Edge::ask(if escaping { retired(a) } else { a });
        assert!(!first.pend(&mut first_asks));
        assert!(!second.pend(&mut second_asks));
        assert_eq!(selecting.pend(&mut select), !escaping);
        if !escaping {
            // SAFETY: the edge reported a cycle.
            unsafe {
                let fault = hew_actor_wait_edge_fault(select.0);
                crate::fault::hew_fault_drop(fault);
            }
        }
    }
}

#[test]
fn readiness_breaks_old_dependencies_before_actor_resumption() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let (x, y) = (actors.handler(0), actors.handler(1));
    let mut first = Edge::ask(b);
    let mut second = Edge::new(2, &[a]);
    assert!(!x.pend(&mut first));
    ready(a);
    assert!(!y.pend(&mut second));
    assert!(x.pend(&mut first));
}

#[test]
fn stable_knot_is_reported_with_its_path() {
    let actors = Actors::install(3);
    let [x, y, z] = [0, 1, 2].map(|index| actors.incarnation(index));
    let [at_x, at_y, at_z] = [0, 1, 2].map(|index| actors.handler(index));
    let mut y_on_z = Edge::ask(z);
    let mut z_on_x = Edge::ask(x);
    let mut x_on_y = Edge::ask(y);
    assert!(!at_y.pend(&mut y_on_z));
    assert!(!at_z.pend(&mut z_on_x));
    assert!(at_x.pend(&mut x_on_y));
    let ids = [x, y, z, x].map(|actor| crate::pid::hew_pid_serial(actor.actor_id()).to_string());
    assert_eq!(
        x_on_y.diagnostic().unwrap(),
        format!("local actor wait cycle at ask: {}", ids.join(" -> "))
    );
}

#[test]
fn owner_woken_during_the_walk_is_not_faulted() {
    let actors = Actors::install(3);
    let [x, y, w] = [0, 1, 2].map(|index| actors.incarnation(index));
    let (at_x, at_y) = (actors.handler(0), actors.handler(1));
    let mut y_on_w = Edge::ask(w);
    let mut x_on_y = Edge::ask(y);
    let mut y_on_x = Edge::ask(x);
    assert!(!at_y.pend(&mut y_on_w));
    assert!(!at_x.pend(&mut x_on_y));
    let cycle = confirm_with(&x_on_y, x, y, || {
        // W replies to Y, Y's handler finishes and replies to X, and Y's next
        // handler asks X.
        ready(y);
        ready(x);
        assert!(!at_y.pend(&mut y_on_x));
    });
    assert_eq!(cycle, 0, "a satisfied ask closed no cycle");
    assert!(x_on_y.diagnostic().is_none());
}

#[test]
fn actor_woken_after_its_read_is_not_part_of_a_later_knot() {
    let actors = Actors::install(3);
    let [x, y, z] = [0, 1, 2].map(|index| actors.incarnation(index));
    let [at_x, at_y, at_z] = [0, 1, 2].map(|index| actors.handler(index));
    let mut y_on_z = Edge::ask(z);
    let mut x_on_y = Edge::ask(y);
    let mut z_on_x = Edge::ask(x);
    assert!(!at_y.pend(&mut y_on_z));
    assert!(!at_x.pend(&mut x_on_y));
    let cycle = confirm_with(&x_on_y, x, z, || {
        // Z replies to Y after Y was read; Y's handler finishes and Y runs on
        // while Z's next handler asks X.
        ready(y);
        assert!(!at_z.pend(&mut z_on_x));
    });
    assert_eq!(cycle, 0, "Y was runnable when Z closed the loop");
    assert!(LiveTurns
        .with_turn(x, |turn| turn.handler.is_pending())
        .unwrap());
}

#[test]
fn re_pended_registration_was_not_pending_throughout() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let at_a = actors.handler(0);
    let mut edge = Edge::new(1, &[b]);
    let read = |actor| {
        LiveTurns
            .with_turn(actor, |turn| turn.handler.snapshot_if_pending())
            .flatten()
            .expect("pending")
    };
    let since = |node: &slot::PendingNode| {
        LiveTurns
            .with_turn(a, |turn| turn.handler.pending_since(node))
            .unwrap()
    };
    assert!(!at_a.pend(&mut edge));
    let first = read(a);
    assert!(since(&first));
    // A capacity wake that loses the race re-pends the same wait.
    ready(a);
    assert!(!at_a.pend(&mut edge));
    let second = read(a);
    assert_eq!(second.seq, first.seq);
    assert_eq!(second.primary_target, first.primary_target);
    assert!(!since(&first));
    assert!(since(&second));
}

#[test]
fn a_wait_outside_an_actor_turn_registers_nothing() {
    let actors = Actors::install(1);
    let outside = Poller::new(HewExecutionContext::default(), None);
    let mut edge = Edge::ask(actors.incarnation(0));
    assert!(!outside.pend(&mut edge));
    // SAFETY: the fixture drives this live edge.
    assert!(unsafe { (*edge.0).handler.is_none() && (*edge.0).binding.is_none() });
    // SAFETY: the poller's state is live.
    let seq = outside.run(|| unsafe { hew_actor_turn_wait_prepare(outside.state) });
    assert_eq!(seq, 0);
}

#[test]
fn a_turn_is_stuck_only_with_every_task_parked_in_the_graph() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let (handler, caller) = (actors.handler(0), actors.handler(1));
    let (looped, napping) = (actors.fork(0), actors.fork(0));
    let mut call = Edge::ask(b);
    let mut call_back = Edge::ask(a);
    assert!(!looped.pend(&mut call));
    handler.await_tasks();
    // `napping` waits on a timer: it registers nothing and is not parked.
    assert!(!caller.pend(&mut call_back));
    assert!(!looped.woken.take_ready());
    napping.finish(None);
    assert!(
        looped.woken.take_ready(),
        "the cycle its end closed is reported at the turn's wait on an actor"
    );
    looped.task().wake();
    assert!(looped.pend(&mut call));
    looped.finish(Some(a));
}

#[test]
fn a_wake_of_a_task_withdraws_its_dependency() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let (handler, caller) = (actors.handler(0), actors.handler(1));
    let task = actors.fork(0);
    let mut call = Edge::ask(b);
    let mut call_back = Edge::ask(a);
    assert!(!task.pend(&mut call));
    handler.await_tasks();
    task.task().wake();
    assert!(
        !caller.pend(&mut call_back),
        "the answered call is no longer awaited"
    );
    task.finish(Some(a));
}

#[test]
fn a_turn_depends_on_every_call_it_forked() {
    let actors = Actors::install(3);
    let [a, b, c] = [0, 1, 2].map(|index| actors.incarnation(index));
    for looped_first in [true, false] {
        let (handler, caller) = (actors.handler(0), actors.handler(1));
        let (first, second) = (actors.fork(0), actors.fork(0));
        let (looped, other) = if looped_first {
            (&first, &second)
        } else {
            (&second, &first)
        };
        let mut call = Edge::ask(b);
        let mut unrelated = Edge::ask(c);
        let mut call_back = Edge::ask(a);
        assert!(!looped.pend(&mut call));
        assert!(!other.pend(&mut unrelated));
        handler.await_tasks();
        assert!(!caller.pend(&mut call_back), "`c` can still answer");
        // `c` answers: the task that asked it ends and wakes the handler,
        // which now awaits the call to `b`.
        other.task().wake();
        drop(unrelated);
        other.finish(Some(a));
        assert!(!looped.woken.take_ready(), "the handler still runs");
        handler.await_tasks();
        assert!(looped.woken.take_ready());
        looped.task().wake();
        assert!(looped.pend(&mut call));
        drop(call);
        looped.finish(Some(a));
    }
}

#[test]
fn a_selection_of_tasks_alone_reports_at_another_wait() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let (handler, caller) = (actors.handler(0), actors.handler(1));
    let task = actors.fork(0);
    let mut call = Edge::ask(b);
    let mut call_back = Edge::ask(a);
    let mut select = Edge::new(SELECT, &[]);
    assert!(!task.pend(&mut call));
    assert!(!caller.pend(&mut call_back));
    assert!(!handler.pend(&mut select));
    assert!(select.diagnostic().is_none());
    assert!(task.woken.take_ready());
    task.task().wake();
    task.finish(Some(a));
}

#[test]
fn mandatory_cleanup_takes_part_in_a_cycle_that_another_wait_reports() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let (cleaning, asking) = (actors.handler(0), actors.handler(1));
    let mut cleanup = Edge::new(MANDATORY_CLEANUP, &[b]);
    let mut ask = Edge::ask(a);
    assert!(!asking.pend(&mut ask));
    crate::test_actor::assert_not_woken(&actors.scheduler, &actors.tracked[1], "asking handler");
    assert!(!cleaning.pend(&mut cleanup));
    assert!(cleanup.diagnostic().is_none());
    crate::test_actor::assert_woken(&actors.scheduler, &actors.tracked[1], "asking handler");
    assert!(asking.pend(&mut ask));
}

#[test]
fn a_construction_waits_for_its_actor_and_the_continuation_that_spawns_it() {
    let actors = Actors::install(3);
    let [a, b, c] = [0, 1, 2].map(|index| actors.incarnation(index));
    let (spawning, caller, inner) = (actors.handler(0), actors.handler(2), actors.handler(0));
    // `inner` runs `b`'s construction on `a`'s handler.
    // SAFETY: the fixture owns both states.
    let (construction, waker) = unsafe {
        let construction = Construction::new((*spawning.state).execution().waker(), None);
        (*inner.state)
            .execution_mut()
            .set_construction(Some(construction.clone()));
        let waker = Construction::waker(&construction);
        (construction, waker)
    };
    construction.begin(b);
    let mut ask = Edge::ask(c);
    let mut call_back = Edge::ask(b);
    assert!(!inner.pend(&mut ask));
    // The answered construction waits on nothing, and neither does `a`.
    waker.wake();
    assert!(spawning.woken.take_ready());
    ready(a);
    assert!(!caller.pend(&mut call_back));
    // Until it is answered, `c` cannot ask the actor it constructs...
    assert!(inner.pend(&mut ask));
    ready(c);
    // ...nor the one that waits for the construction.
    let mut through_spawner = Edge::ask(a);
    assert!(!inner.pend(&mut ask));
    assert!(caller.pend(&mut through_spawner));
    // A published actor's turn is its own again.
    construction.end();
    ready(a);
    ready(b);
    ready(c);
    assert!(!inner.pend(&mut ask));
    assert!(LiveTurns
        .with_turn(b, |turn| !turn.handler.is_pending())
        .unwrap());
}

#[test]
fn a_wait_registers_with_the_continuation_that_polls_it() {
    let actors = Actors::install(2);
    let (a, b) = (actors.incarnation(0), actors.incarnation(1));
    let handler = actors.handler(0);
    let task = actors.fork(0);
    let mut wait = Edge::ask(b);
    assert!(!handler.pend(&mut wait));
    // A generator suspended in its wait moved to a task.
    ready(a);
    assert!(!task.pend(&mut wait));
    assert!(LiveTurns
        .with_turn(a, |turn| !turn.handler.is_pending())
        .unwrap());
    assert!(task.task().slot.is_pending());
    task.task().wake();
    drop(wait);
    task.finish(None);
}

#[test]
fn a_moved_task_belongs_to_its_new_turn() {
    let actors = Actors::install(3);
    let [a, b, c] = [0, 1, 2].map(|index| actors.incarnation(index));
    let [old, new, caller] = [0, 1, 2].map(|index| actors.handler(index));
    let task = actors.fork(0);
    let mut call = Edge::ask(c);
    let mut old_call = Edge::ask(c);
    let mut to_old = Edge::ask(a);
    assert!(!task.pend(&mut call));
    rehome(task.task.as_ref().unwrap(), b);
    // `a`'s turn has no tasks left, so its handler alone decides.
    assert!(!old.pend(&mut old_call));
    assert!(caller.pend(&mut to_old), "a waits on c alone");
    ready(a);
    ready(c);
    let mut to_new = Edge::ask(b);
    new.await_tasks();
    assert!(caller.pend(&mut to_new), "b waits on c through its task");
    task.task().wake();
    drop(call);
    task.finish(Some(b));
}

#[test]
fn a_selection_collects_the_waits_its_arms_leave_pending() {
    let actors = Actors::install(2);
    let b = actors.incarnation(1);
    let handler = actors.handler(0);
    let mut nested = Edge::ask(b);
    // SAFETY: the poller's state outlives the collection.
    let parked = handler.run(|| unsafe {
        let collecting = Alternatives::begin(handler.state).expect("an actor turn");
        hew_actor_wait_edge_prepare(nested.0, handler.state);
        assert_eq!(hew_actor_wait_edge_pending(nested.0), 0);
        collecting.end()
    });
    assert_eq!(parked, Some(vec![b]));
    assert!(LiveTurns
        .with_turn(actors.incarnation(0), |turn| !turn.handler.is_pending())
        .unwrap());
    // Polled on its own again, it registers for itself.
    assert!(!handler.pend(&mut nested));
    // SAFETY: as above; an arm with no wait of its own parks outside.
    let outside = handler.run(|| unsafe {
        Alternatives::begin(handler.state)
            .expect("an actor turn")
            .end()
    });
    assert_eq!(outside, None);
}

/// Probes a remote wait sends, kept for the test to deliver.
#[derive(Default)]
struct Outbox(Mutex<Vec<crate::envelope::WaitProbe>>);

impl remote::Escape for Outbox {
    fn forward(&self, probe: crate::envelope::WaitProbe) {
        self.0.lock_or_recover().push(probe);
    }
}

impl Outbox {
    fn take(&self) -> Vec<crate::envelope::WaitProbe> {
        std::mem::take(&mut *self.0.lock_or_recover())
    }
}

impl Edge {
    /// A call to an actor of another node whose probes land in `outbox`.
    fn remote(outbox: &Arc<Outbox>) -> Self {
        let escape: Arc<dyn remote::Escape> = outbox.clone();
        let edge = HewActorWaitEdge::alloc(Some(remote::register(escape)), Box::default(), ASK);
        // SAFETY: the edge was just allocated.
        unsafe { (*edge).owns_remote = true };
        Self(edge)
    }
}

#[test]
fn a_cycle_through_another_node_faults_one_of_its_waits() {
    // Two actors stand for two nodes: `x` calls `y` over the wire and `y`
    // calls back. Each call's probes arrive at the other actor.
    for _ in 0..16 {
        let actors = Actors::install(2);
        let (x, y) = (actors.incarnation(0), actors.incarnation(1));
        let (at_x, at_y) = (actors.handler(0), actors.handler(1));
        let (to_y, to_x) = (Arc::new(Outbox::default()), Arc::new(Outbox::default()));
        let mut x_calls_y = Edge::remote(&to_y);
        let mut y_calls_x = Edge::remote(&to_x);
        assert!(!at_x.pend(&mut x_calls_y));
        // `y` has not called back yet: its turn is not stuck, so the probe ends.
        for probe in to_y.take() {
            remote::on_probe(y, probe);
        }
        assert!(to_x.take().is_empty());
        assert!(!at_y.pend(&mut y_calls_x));
        // Deliver until no probe is in flight.
        loop {
            let (for_x, for_y) = (to_x.take(), to_y.take());
            if for_x.is_empty() && for_y.is_empty() {
                break;
            }
            for probe in for_x {
                remote::on_probe(x, probe);
            }
            for probe in for_y {
                remote::on_probe(y, probe);
            }
        }
        let faulted = [at_x.pend(&mut x_calls_y), at_y.pend(&mut y_calls_x)];
        assert_eq!(
            faulted.iter().filter(|fault| **fault).count(),
            1,
            "exactly one wait of the cycle faults: {faulted:?}"
        );
        let edge = if faulted[0] { &x_calls_y } else { &y_calls_x };
        assert!(edge
            .diagnostic()
            .unwrap()
            .starts_with("actor wait cycle across nodes at ask: "));
        // The report resumed the faulted turn's handler.
        while actors.scheduler.pop_global().is_some() {}
    }
}

#[test]
fn a_cycle_through_a_local_turn_and_another_node_faults() {
    let actors = Actors::install(3);
    let [x, relay, y] = [0, 1, 2].map(|index| actors.incarnation(index));
    let [at_x, at_relay, at_y] = [0, 1, 2].map(|index| actors.handler(index));
    let (to_y, to_x) = (Arc::new(Outbox::default()), Arc::new(Outbox::default()));
    // `x` waits on `relay` locally, `relay` on `y` remotely, `y` on `x`.
    let mut relay_calls_y = Edge::remote(&to_y);
    let mut x_asks_relay = Edge::ask(relay);
    let mut y_calls_x = Edge::remote(&to_x);
    assert!(!at_relay.pend(&mut relay_calls_y));
    assert!(!at_x.pend(&mut x_asks_relay));
    assert!(!at_y.pend(&mut y_calls_x));
    for _ in 0..4 {
        for probe in to_x.take() {
            remote::on_probe(x, probe);
        }
        for probe in to_y.take() {
            remote::on_probe(y, probe);
        }
    }
    let faulted = [
        at_relay.pend(&mut relay_calls_y),
        at_y.pend(&mut y_calls_x),
        at_x.pend(&mut x_asks_relay),
    ];
    assert_eq!(
        faulted.iter().filter(|fault| **fault).count(),
        1,
        "{faulted:?}"
    );
    assert!(!faulted[2], "the local wait is not the one a probe closes");
    // The report resumed the faulted turn's handler.
    while actors.scheduler.pop_global().is_some() {}
}

#[test]
fn a_cycle_through_another_node_wakes_a_wait_in_an_ordinary_function() {
    // Both calls wait on parked stacks, which a resumed turn never reaches:
    // the report must wake the faulted wait itself.
    for _ in 0..16 {
        let actors = Actors::install(2);
        let (x, y) = (actors.incarnation(0), actors.incarnation(1));
        let (at_x, at_y) = (actors.stack_handler(0), actors.stack_handler(1));
        let (to_y, to_x) = (Arc::new(Outbox::default()), Arc::new(Outbox::default()));
        let mut x_calls_y = Edge::remote(&to_y);
        let mut y_calls_x = Edge::remote(&to_x);
        assert!(!at_x.pend(&mut x_calls_y));
        assert!(!at_y.pend(&mut y_calls_x));
        loop {
            let (for_x, for_y) = (to_x.take(), to_y.take());
            if for_x.is_empty() && for_y.is_empty() {
                break;
            }
            for probe in for_x {
                remote::on_probe(x, probe);
            }
            for probe in for_y {
                remote::on_probe(y, probe);
            }
        }
        let woken = [at_x.woken.take_ready(), at_y.woken.take_ready()];
        assert_eq!(
            woken.iter().filter(|woken| **woken).count(),
            1,
            "the report wakes exactly the faulted wait: {woken:?}"
        );
        let poller = if woken[0] { &at_x } else { &at_y };
        let edge = if woken[0] {
            &mut x_calls_y
        } else {
            &mut y_calls_x
        };
        assert!(poller.pend(edge), "the woken wait faults on its next poll");
        assert!(
            actors.scheduler.pop_global().is_none(),
            "no turn resumption stands in for the wake"
        );
    }
}

#[test]
fn a_local_cycle_closed_by_a_task_wakes_a_wait_in_an_ordinary_function() {
    let actors = Actors::install(2);
    let (x, y) = (actors.incarnation(0), actors.incarnation(1));
    let (at_x, at_y) = (actors.stack_handler(0), actors.handler(1));
    let worker = actors.fork(0);
    let mut x_asks_y = Edge::ask(y);
    let mut y_asks_x = Edge::ask(x);
    // `x`'s task still runs, so neither wait closes a cycle yet.
    assert!(!at_x.pend(&mut x_asks_y));
    assert!(!at_y.pend(&mut y_asks_x));
    // The task's end cannot fault, but leaves `x`'s turn stuck on `y` and
    // `y`'s on `x`: its report must wake the wait parked on `x`'s stack.
    worker.finish(None);
    assert!(at_x.woken.take_ready());
    assert!(actors.scheduler.pop_global().is_none());
    assert!(at_x.pend(&mut x_asks_y));
}

#[test]
fn a_set_waiting_on_two_remote_actors_starts_no_probe() {
    let actors = Actors::install(1);
    let at_x = actors.handler(0);
    let worker = actors.fork(0);
    let (first, second) = (Arc::new(Outbox::default()), Arc::new(Outbox::default()));
    let mut handler_calls = Edge::remote(&first);
    let mut task_calls = Edge::remote(&second);
    assert!(!worker.pend(&mut task_calls));
    assert!(!at_x.pend(&mut handler_calls));
    assert!(first.take().is_empty() && second.take().is_empty());
    drop((handler_calls, task_calls));
    worker.finish(None);
}

#[test]
fn a_remote_probe_does_not_retain_a_retired_local_task() {
    let actors = Actors::install(2);
    let relay = actors.incarnation(1);
    let at_relay = actors.handler(1);
    let outbox = Arc::new(Outbox::default());
    let mut request = Edge::remote(&outbox);
    assert!(!at_relay.pend(&mut request));
    assert_eq!(outbox.take().len(), 1);

    // A second actor's fork waits through the relay. Its probe can remain
    // unanswered for as long as the relay's request is in flight.
    let task = {
        let handler = actors.handler(0);
        let worker = actors.fork(0);
        let mut call = Edge::ask(relay);
        handler.await_tasks();
        assert!(!worker.pend(&mut call));
        assert_eq!(outbox.take().len(), 1);
        let task = Arc::downgrade(worker.task.as_ref().unwrap());
        actors.tracked[0].reincarnate_parked();
        task
    };
    assert!(
        task.upgrade().is_none(),
        "probe kept the retired task alive"
    );

    // The relay's own probe still suppresses duplicate sends.
    assert!(!at_relay.pend(&mut request));
    assert!(outbox.take().is_empty());
    drop(request);
    assert_eq!(Arc::strong_count(&outbox), 1);
}

#[test]
fn a_pending_task_can_outlive_its_turn_without_retaining_the_set() {
    let actors = Actors::install(1);
    let owner = actors.incarnation(0);
    let worker = actors.fork(0);
    let mut call = Edge::ask(retired(owner));
    assert!(!worker.pend(&mut call));
    assert!(worker.task().slot.is_pending());
    let tasks = with_turn(owner, |turn| Arc::downgrade(&turn.share_tasks(owner))).unwrap();
    actors.tracked[0].reincarnate_parked();
    assert!(
        tasks.upgrade().is_none(),
        "the task kept its retired turn alive"
    );
    // A late notification must disarm the slot even without a turn to count it.
    worker.task().wake();
    assert!(!worker.task().slot.is_pending());
    drop(call);
    assert_eq!(worker.task().leave(), None);
}

#[test]
fn a_probe_reaching_a_turn_that_still_runs_ends_there() {
    let actors = Actors::install(2);
    let y = actors.incarnation(1);
    let at_x = actors.handler(0);
    let to_y = Arc::new(Outbox::default());
    let mut x_calls_y = Edge::remote(&to_y);
    assert!(!at_x.pend(&mut x_calls_y));
    let probes = to_y.take();
    assert_eq!(probes.len(), 1);
    // A second pend of the same wait sends nothing new.
    assert!(!at_x.pend(&mut x_calls_y));
    assert!(to_y.take().is_empty());
    remote::on_probe(y, probes[0]);
    assert!(!at_x.pend(&mut x_calls_y));
    assert!(to_y.take().is_empty());
    // The edge owns this registration, even when its probe never returns.
    drop(x_calls_y);
    assert_eq!(Arc::strong_count(&to_y), 1);
}

#[test]
fn a_callback_between_task_wait_polls_cannot_lose_both_probes() {
    let actors = Actors::install(2);
    let (x, y) = (actors.incarnation(0), actors.incarnation(1));
    let (handler, echo) = (actors.handler(0), actors.handler(1));
    let worker = actors.fork(0);
    let (to_y, to_x) = (Arc::new(Outbox::default()), Arc::new(Outbox::default()));
    let mut outbound = Edge::remote(&to_y);
    let mut callback = Edge::remote(&to_x);
    handler.await_tasks();
    assert!(!worker.pend(&mut outbound));
    // The original probe reaches the echo before it asks the root.
    for probe in to_y.take() {
        remote::on_probe(y, probe);
    }
    // The callback wakes the handler, but its fork still holds the same
    // outbound request. The echo's probe arrives before the handler parks.
    ready(x);
    assert!(!echo.pend(&mut callback));
    for probe in to_x.take() {
        remote::on_probe(x, probe);
    }
    handler.await_tasks();
    for _ in 0..4 {
        for probe in to_y.take() {
            remote::on_probe(y, probe);
        }
        for probe in to_x.take() {
            remote::on_probe(x, probe);
        }
    }
    let faults = [worker.pend(&mut outbound), echo.pend(&mut callback)];
    assert_eq!(
        faults.iter().filter(|&&fault| fault).count(),
        1,
        "{faults:?}"
    );
    drop((outbound, callback));
    worker.finish(Some(x));
    while actors.scheduler.pop_global().is_some() {}
}

#[test]
fn stream_release_follows_the_reader_and_excludes_a_pending_read() {
    let actors = Actors::install(3);
    let [producer, first, next] = [0, 1, 2].map(|i| actors.incarnation(i));
    let [source, reader, receiver] = [0, 1, 2].map(|i| actors.handler(i));
    let mut ask = Edge::ask(producer);
    let lease = StreamRelease::install(producer, first);
    assert!(reader.pend(&mut ask));
    drop(lease);
    let lease = StreamRelease::install(producer, next);
    assert!(!reader.pend(&mut ask));
    assert!(receiver.pend(&mut Edge::ask(producer)));
    drop(lease);

    // The producer can satisfy a pending read. It cannot answer a second
    // message until the reader releases the turn.
    let mut read = Edge::new(5, &[producer]);
    assert!(!receiver.pend(&mut read));
    assert!(source.pend(&mut Edge::ask(next)));
    ready(next);
    assert!(!source.pend(&mut Edge::ask(next)));
}

/// A crash asked for by another thread withdraws the wait of the turn it is
/// about to cancel. A wait of cleanup outlasts it, and a published crash cuts
/// nothing short: a cycle through either is still found.
#[test]
fn a_crash_withdraws_only_the_wait_it_cancels() {
    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Crash {
        BeforeTheWait,
        AfterTheWait,
        Published,
    }
    for crash in [Crash::BeforeTheWait, Crash::AfterTheWait, Crash::Published] {
        for cancelled in [false, true] {
            let actors = Actors::install(2);
            let (a, b) = (actors.incarnation(0), actors.incarnation(1));
            let (x, y) = (actors.handler(0), actors.handler(1));
            // SAFETY: the fixture keeps the actor and `x`'s state live, and
            // drives both on this thread.
            let actor = unsafe { &*actors.tracked[0].ptr() };
            actor
                .checked_invocation
                .store(x.state.cast(), Ordering::Release);
            if cancelled {
                // SAFETY: as above.
                unsafe { crate::coro_state::hew_coro_state_cancel(x.state) };
            }
            let request = || {
                assert_eq!(
                    actor.external_trap.request(200),
                    crate::actor::TrapRequest::Accepted
                );
                withdraw_for_crash(actor);
            };
            let mut first = Edge::ask(b);
            let mut second = Edge::ask(a);
            if crash != Crash::AfterTheWait {
                request();
            }
            if crash == Crash::Published {
                assert_eq!(actor.external_trap.take(), Some(200));
            }
            assert!(!x.pend(&mut first));
            if crash == Crash::AfterTheWait {
                request();
            }
            assert_eq!(
                y.pend(&mut second),
                cancelled || crash == Crash::Published,
                "{crash:?}, cancelled: {cancelled}"
            );
            actor
                .checked_invocation
                .store(ptr::null_mut(), Ordering::Release);
        }
    }
}
