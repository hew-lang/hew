//! Blocking holds at the supervisor's ordering points, for tests that force
//! one order of events across threads. A test installs [`Reset`], arms a
//! hold for one supervisor or actor at a [`Point`], and the thread that
//! reaches the point for it waits until the test lets it go. Without an
//! installed `Reset` a hit does nothing.

use std::collections::HashMap;
use std::sync::{Condvar, Mutex, MutexGuard};
use std::time::{Duration, Instant};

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
    /// Every incarnation the group took has ended and no longer counts as
    /// taken; the group has not yet started their replacements.
    Rebuild,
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
    /// A set member's start was refused publication and has not yet stopped
    /// the member it built.
    StartRefused,
    /// This supervisor's turn took its held stop and has not yet begun it.
    HeldStopTaken,
    /// This supervisor's teardown took a nested role's slot and has not yet
    /// claimed the nested supervisor's teardown.
    NestedSlotTaken,
    /// A nested supervisor's teardown was claimed and its parent link cut;
    /// it is not yet stopping. `who` is the nested supervisor.
    NestedDetached,
    /// A sweep of settled hand-overs read one of its two tables and is about
    /// to read the other. `who` is [`thread_mark`].
    HandOverSweep,
    /// The last pin of this closing supervisor was released; the edge that
    /// says so is not yet raised.
    PinsDrained,
}

/// A value that names the calling thread, for points that no supervisor or
/// actor names.
pub(crate) fn thread_mark() -> usize {
    thread_local!(static MARK: u8 = const { 0 });
    MARK.with(|mark| std::ptr::from_ref(mark) as usize)
}

#[derive(Debug, Default)]
struct Hold {
    who: usize,
    held: usize,
    steps: usize,
    /// How many held threads a step has let go.
    stepped: usize,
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

/// Let the thread held at `point` go on; the hold stays armed for the next.
pub(crate) fn step(point: Point) {
    let mut guard = HOOKS.lock_or_recover();
    let hold = guard
        .as_mut()
        .and_then(|hooks| hooks.holds.get_mut(&point))
        .expect("the point is held");
    assert!(hold.held > 0, "a thread is held at the point");
    let gone = hold.stepped + 1;
    let who = hold.who;
    hold.steps += 1;
    MOVED.notify_all();
    // The same thread may be back at the point before this returns.
    drop(wait_for(guard, point, Some(who), |hooks| {
        hooks
            .holds
            .get(&point)
            .is_some_and(|hold| hold.stepped < gone)
    }));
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
    drop(wait_for(
        HOOKS.lock_or_recover(),
        point,
        Some(who),
        |hooks| {
            hooks
                .hits
                .get(&(point, who))
                .is_none_or(|hits| *hits < count)
        },
    ));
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
    fn a_wait_for_a_hit_that_never_comes_fails_naming_it() {
        let _rt = crate::runtime_test_guard();
        let _hooks = Reset::install();
        hit(Point::Take, 7);
        HOOKS
            .lock_or_recover()
            .as_mut()
            .expect("installed")
            .deadline = Duration::from_millis(20);
        let failure =
            std::panic::catch_unwind(|| wait_hits(Point::Built, 3, 1)).expect_err("the wait fails");
        let message = failure
            .downcast_ref::<String>()
            .expect("the failure names the wait");
        assert!(
            message.contains("no thread reached Built for Some(3)"),
            "{message}"
        );
        assert!(message.contains("(Take, 7): 1"), "{message}");
    }
}
