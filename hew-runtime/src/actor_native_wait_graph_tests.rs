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
        unsafe { (*poller.state).execution_mut().produces = true };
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
        (*inner.state).execution_mut().construction = Some(construction.clone());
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
