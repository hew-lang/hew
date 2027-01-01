//! Blocking holds at the supervisor's ordering points, for tests that force
//! one order of events across threads. A test installs [`Reset`], arms a
//! hold for one supervisor or actor at a [`Point`], and the thread that
//! reaches the point for it waits until the test lets it go. Without an
//! installed `Reset` a hit does nothing.

use std::collections::HashMap;
use std::sync::{Condvar, Mutex, MutexGuard};
use std::time::{Duration, Instant};

use crate::util::MutexExt;

/// Where a thread can be held. `who` is the supervisor's address, the
/// actor's id at [`Point::TurnCrashed`], [`Point::CleanupQueueing`],
/// [`Point::TurnSettled`], [`Point::TurnSought`], [`Point::ActorEnd`],
/// [`Point::RoleObserved`] and [`Point::TurnOver`], or the supervisor's token at
/// [`Point::RestartDecided`], [`Point::DelayArming`],
/// [`Point::GiveUpDecided`] and [`Point::RoleRead`], or the observer's
/// reference at [`Point::RemoteObserved`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Point {
    /// A restart of this supervisor is about to build a replacement.
    Constructing,
    /// A replacement is in its role in this supervisor, which has yet to let it
    /// run.
    Replaced,
    /// This actor's turn crashed, and its worker has yet to tell anyone.
    TurnCrashed,
    /// This actor's end has cleanup to run, which is about to be queued.
    CleanupQueueing,
    /// This actor's turn found no more messages, and whatever came meanwhile,
    /// such as its stop, is yet to be looked at.
    TurnSettled,
    /// A look for ordinary work read this actor's turn, and has yet to read
    /// whether the actor ends.
    TurnSought,
    /// This actor's cleanup is over and its end is about to be published.
    ActorEnd,
    /// A set member's `init` returned; its start is about to ask for
    /// publication.
    MemberBuilt,
    /// This supervisor's tree admitted a set member that has yet to be told its
    /// place.
    MemberAdmitted,
    /// A set member may run, and what its joining left to do is not yet done.
    MemberReleased,
    /// The last pin of this closing supervisor was released; the edge that
    /// says so is not yet raised.
    PinsDrained,
    /// This supervisor's teardown found workers to run it and is about to be
    /// queued for them.
    TeardownQueueing,
    /// This supervisor restarts a role, which is about to be reported.
    RestartDecided,
    /// This supervisor's restart waits out a delay, which has yet to be put on
    /// the wheel.
    DelayArming,
    /// This supervisor's budget is spent, which is about to be reported.
    GiveUpDecided,
    /// A restart wait read a role of this supervisor as live and is about to ask
    /// what can still change it.
    RoleRead,
    /// An observation found the child in this role and is about to pin it.
    RoleObserved,
    /// An observation from another node found what it answers for and is about
    /// to answer.
    RemoteObserved,
    /// A look for the program's work found no turn, and has yet to look at the
    /// timers and trees. `who` is zero.
    WorkSought,
    /// A look for ordinary work found nothing in the trees, and has yet to look
    /// at the actors. `who` is zero.
    TurnsSought,
    /// A shutdown request is about to close admission. `who` is zero.
    AdmissionClosing,
    /// This actor's turn is over and its worker is about to release it.
    TurnOver,
    /// Runtime cleanup listed the live actors, for `who` 0, and is about to
    /// release their parked turns.
    TurnsRetiring,
}

#[derive(Debug, Default)]
struct Hold {
    who: usize,
    held: usize,
}

struct Hooks {
    holds: HashMap<Point, Hold>,
    hits: HashMap<(Point, usize), usize>,
    /// How long a test waits for the threads it orders before it fails.
    deadline: Duration,
}

impl Default for Hooks {
    fn default() -> Self {
        Self {
            holds: HashMap::new(),
            hits: HashMap::new(),
            deadline: Duration::from_mins(1),
        }
    }
}

static HOOKS: Mutex<Option<Hooks>> = Mutex::new(None);
static MOVED: Condvar = Condvar::new();

fn wait(guard: MutexGuard<'static, Option<Hooks>>) -> MutexGuard<'static, Option<Hooks>> {
    MOVED
        .wait(guard)
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// Wait on behalf of a test until `waiting` is false. Past the deadline the
/// wait fails the test, naming what it waited for and every hold and hit:
/// the order it forces never came. The deadline only ever fails a test.
fn wait_for(
    mut guard: MutexGuard<'static, Option<Hooks>>,
    point: Point,
    who: Option<usize>,
    mut waiting: impl FnMut(&Hooks) -> bool,
) -> MutexGuard<'static, Option<Hooks>> {
    let started = Instant::now();
    loop {
        let hooks = guard.as_ref().expect("order hooks are installed");
        if !waiting(hooks) {
            return guard;
        }
        let deadline = hooks.deadline;
        let Some(left) = deadline.checked_sub(started.elapsed()) else {
            let message = format!(
                "order hooks: no thread reached {point:?} for {who:?} within {deadline:?}; \
                 holds {:?}, hits {:?}",
                hooks.holds, hooks.hits
            );
            drop(guard);
            panic!("{message}");
        };
        guard = MOVED
            .wait_timeout(guard, left)
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .0;
    }
}

/// `who` reached `point`: count it, and wait here while a hold is armed for
/// it.
pub(crate) fn hit(point: Point, who: usize) {
    let mut guard = HOOKS.lock_or_recover();
    let Some(hooks) = guard.as_mut() else {
        return;
    };
    *hooks.hits.entry((point, who)).or_default() += 1;
    MOVED.notify_all();
    match hooks.holds.get_mut(&point) {
        Some(hold) if hold.who == who => hold.held += 1,
        _ => return,
    }
    loop {
        match guard.as_mut().and_then(|hooks| hooks.holds.get_mut(&point)) {
            Some(hold) if hold.who == who => {}
            _ => break,
        }
        guard = wait(guard);
    }
    MOVED.notify_all();
}

/// Hold every later arrival of `who` at `point`. A thread held there for
/// another goes on.
pub(crate) fn hold(point: Point, who: usize) {
    let mut guard = HOOKS.lock_or_recover();
    let hooks = guard.as_mut().expect("order hooks are installed");
    hooks.holds.insert(
        point,
        Hold {
            who,
            ..Hold::default()
        },
    );
    MOVED.notify_all();
}

/// Wait until a thread is held at `point`.
pub(crate) fn wait_held(point: Point) {
    let guard = HOOKS.lock_or_recover();
    let who = guard
        .as_ref()
        .and_then(|hooks| hooks.holds.get(&point))
        .map(|hold| hold.who);
    drop(wait_for(guard, point, who, |hooks| {
        hooks.holds.get(&point).is_none_or(|hold| hold.held == 0)
    }));
}

/// How often `who` has reached `point`, held there or not.
pub(crate) fn arrivals(point: Point, who: usize) -> usize {
    let guard = HOOKS.lock_or_recover();
    guard
        .as_ref()
        .and_then(|hooks| hooks.hits.get(&(point, who)).copied())
        .unwrap_or_default()
}

/// Disarm the hold at `point` and let every thread held there go on.
pub(crate) fn release(point: Point) {
    if let Some(hooks) = HOOKS.lock_or_recover().as_mut() {
        hooks.holds.remove(&point);
    }
    MOVED.notify_all();
}

/// Installs the hooks, and releases and removes them however the test ends.
pub(crate) struct Reset;

impl Reset {
    pub(crate) fn install() -> Self {
        *HOOKS.lock_or_recover() = Some(Hooks::default());
        Self
    }
}

impl Drop for Reset {
    fn drop(&mut self) {
        *HOOKS.lock_or_recover() = None;
        MOVED.notify_all();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_wait_for_a_thread_that_never_comes_fails_naming_it() {
        let _rt = crate::runtime_test_guard();
        let _hooks = Reset::install();
        hit(Point::Constructing, 7);
        hold(Point::MemberBuilt, 3);
        HOOKS
            .lock_or_recover()
            .as_mut()
            .expect("installed")
            .deadline = Duration::from_millis(20);
        let failure =
            std::panic::catch_unwind(|| wait_held(Point::MemberBuilt)).expect_err("the wait fails");
        let message = failure
            .downcast_ref::<String>()
            .expect("the failure names the wait");
        assert!(
            message.contains("no thread reached MemberBuilt for Some(3)"),
            "{message}"
        );
        assert!(message.contains("(Constructing, 7): 1"), "{message}");
    }
}
