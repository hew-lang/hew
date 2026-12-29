//! Blocking holds at the supervisor's ordering points, for tests that force
//! one order of events across threads. A test installs [`Reset`], arms a
//! hold for one supervisor or actor at a [`Point`], and the thread that
//! reaches the point for it waits until the test lets it go. Without an
//! installed `Reset` a hit does nothing.

use std::collections::HashMap;
use std::sync::{Condvar, Mutex, MutexGuard};

use crate::util::MutexExt;

/// Where a thread can be held. `who` is the supervisor's address, or the
/// actor's id at [`Point::ActorEnd`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Point {
    /// A failure is about to take the supervisor's group restart.
    Take,
    /// A pass holds the group and is about to put it back in the roster.
    GroupReturning,
    /// The group is about to build its next replacement.
    Constructing,
    /// Every replacement is built; the events deferred meanwhile are still
    /// buffered.
    Built,
    /// A nested supervisor's escalation was handed to this parent.
    EscalationSent,
    /// A pass of the group took one role and has not yet looked whether
    /// the stop it began there ended.
    RoleTaken,
    /// This parent's group began a nested supervisor's stop.
    NestedStopBegun,
    /// This supervisor's teardown is about to look at what it waits on.
    TeardownPoll,
    /// This supervisor's teardown finished.
    TeardownDone,
    /// This actor's cleanup is over and its end is about to be published.
    ActorEnd,
    /// A set member's `init` returned; its start is about to ask for
    /// publication.
    MemberBuilt,
    /// This supervisor's teardown took a nested role's slot and has not yet
    /// claimed the nested supervisor's teardown.
    NestedSlotTaken,
    /// A nested supervisor's teardown was claimed and its parent link cut;
    /// it is not yet stopping. `who` is the nested supervisor.
    NestedDetached,
    /// A sweep of settled hand-overs read one of its two tables and is about
    /// to read the other. `who` is [`thread_mark`].
    HandOverSweep,
}

/// A value that names the calling thread, for points that no supervisor or
/// actor names.
pub(crate) fn thread_mark() -> usize {
    thread_local!(static MARK: u8 = const { 0 });
    MARK.with(|mark| std::ptr::from_ref(mark) as usize)
}

#[derive(Default)]
struct Hold {
    who: usize,
    held: usize,
    steps: usize,
    /// How many held threads a step has let go.
    stepped: usize,
}

#[derive(Default)]
struct Hooks {
    holds: HashMap<Point, Hold>,
    hits: HashMap<(Point, usize), usize>,
}

static HOOKS: Mutex<Option<Hooks>> = Mutex::new(None);
static MOVED: Condvar = Condvar::new();

fn wait(guard: MutexGuard<'static, Option<Hooks>>) -> MutexGuard<'static, Option<Hooks>> {
    MOVED
        .wait(guard)
        .unwrap_or_else(std::sync::PoisonError::into_inner)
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
            Some(hold) if hold.who == who && hold.steps == 0 => {}
            Some(hold) if hold.who == who => {
                hold.steps -= 1;
                hold.held -= 1;
                hold.stepped += 1;
                break;
            }
            _ => break,
        }
        guard = wait(guard);
    }
    MOVED.notify_all();
}

/// Hold every later arrival of `who` at `point`.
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
}

/// Wait until a thread is held at `point`. The test runner's timeout is the
/// hang guard.
pub(crate) fn wait_held(point: Point) {
    let mut guard = HOOKS.lock_or_recover();
    while guard
        .as_ref()
        .and_then(|hooks| hooks.holds.get(&point))
        .is_none_or(|hold| hold.held == 0)
    {
        guard = wait(guard);
    }
}

/// Let the thread held at `point` go on; the hold stays armed for the next.
pub(crate) fn step(point: Point) {
    let mut guard = HOOKS.lock_or_recover();
    let hold = guard
        .as_mut()
        .and_then(|hooks| hooks.holds.get_mut(&point))
        .expect("the point is held");
    assert!(hold.held > 0, "a thread is held at the point");
    let gone = hold.stepped + 1;
    hold.steps += 1;
    MOVED.notify_all();
    // The same thread may be back at the point before this returns.
    while guard
        .as_ref()
        .and_then(|hooks| hooks.holds.get(&point))
        .is_some_and(|hold| hold.stepped < gone)
    {
        guard = wait(guard);
    }
}

/// Disarm the hold at `point` and let every thread held there go on.
pub(crate) fn release(point: Point) {
    if let Some(hooks) = HOOKS.lock_or_recover().as_mut() {
        hooks.holds.remove(&point);
    }
    MOVED.notify_all();
}

/// Wait until `who` has reached `point` `count` times.
pub(crate) fn wait_hits(point: Point, who: usize, count: usize) {
    let mut guard = HOOKS.lock_or_recover();
    while guard
        .as_ref()
        .and_then(|hooks| hooks.hits.get(&(point, who)))
        .is_none_or(|hits| *hits < count)
    {
        guard = wait(guard);
    }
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
