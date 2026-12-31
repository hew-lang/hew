//! A crash of a role a group restart has taken, ruled while the group's
//! dispatch holds it out of the roster.
//!
//! The tree is a `one_for_all` supervisor at `intensity: 1` over the leaves
//! `a`, `x` and `w`. `x` crashes and the group restart it starts is held at
//! one point of its dispatch while `a` crashes on another worker. A crash
//! ruled while the group still takes `a` joins it and charges nothing more
//! (spec 5.3, 5.4), so the supervisor keeps running. Once every incarnation
//! the group took has ended, a crash in a role is a replacement's: a new
//! failure, charged, and the supervisor gives up.

use super::escalation_order_tests::is_idle;
use super::order_hooks::{self as order, Point};
use super::temporary_role_order_tests::{role_of, spawn_leaf, spawn_supervisor, FAIL, LEAVES};
use super::*;
use crate::lifetime::local_handles::{self, HewLocalPidId};

/// Where the group's dispatch is held while `a` crashes.
#[derive(Clone, Copy)]
enum Held {
    /// The restart is charged and has not yet taken the group.
    Take,
    /// A pass took `w` and holds the group out of the roster.
    RoleTaken,
}

fn id_of(token: HewLocalPidId) -> usize {
    let pin = crate::lifetime::live_actors::pin_actor(token).expect("the leaf is live");
    usize::try_from(pin.actor().id).expect("an actor id fits usize")
}

fn crash(token: HewLocalPidId) {
    let pin = crate::lifetime::live_actors::pin_actor(token).expect("the leaf is live");
    // SAFETY: the pin keeps the leaf live for the send.
    unsafe { crate::actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
}

/// Whether the root gave up and, while it runs, the restarts charged: once it
/// gave up, or once no group is pending, `leaves` leaves have started and the
/// turn that started them has ended. A dispatch holds its group out of the
/// roster, and it recovers the crashes only after the last leaf has started.
fn settled(root: HewLocalPidId, leaves: usize) -> (bool, Option<u64>) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        assert!(
            std::time::Instant::now() < deadline,
            "the root never settled"
        );
        let Some(pin) = local_handles::pin_current_supervisor(root) else {
            // A root that gave up has ended.
            return (true, None);
        };
        let sup = pin.supervisor();
        // SAFETY: the pin keeps the root and its roster live.
        let (pending, charged) = unsafe {
            let roster = (*sup).roster.lock_or_recover();
            (
                roster.pending_group_restart.is_some(),
                restart_within_window((*sup).window_ns, &roster.restart_times),
            )
        };
        // SAFETY: as above.
        let (cancelled, idle) = unsafe { ((*sup).cancelled.load(Ordering::Acquire), is_idle(sup)) };
        if cancelled || (idle && !pending && LEAVES.lock_or_recover().len() == leaves) {
            return (cancelled, Some(charged));
        }
        drop(pin);
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
}

/// Build the tree and return the root and its leaves `a`, `x`, `w`.
fn tree() -> (HewLocalPidId, *mut HewSupervisor, [HewLocalPidId; 3]) {
    LEAVES.lock_or_recover().clear();
    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    let roles = [
        role_of(ROLE_KIND_ACTOR, RESTART_PERMANENT, spawn_leaf),
        HewNativeChildSpec {
            startup_rank: 1,
            ..role_of(ROLE_KIND_ACTOR, RESTART_PERMANENT, spawn_leaf)
        },
        HewNativeChildSpec {
            startup_rank: 2,
            ..role_of(ROLE_KIND_ACTOR, RESTART_PERMANENT, spawn_leaf)
        },
    ];
    // SAFETY: this test owns the tree until its stop.
    let root = unsafe { spawn_supervisor(STRATEGY_ONE_FOR_ALL, 1, &roles, waker.descriptor()) };
    let who = local_handles::pin_current_supervisor(root)
        .expect("the root is live")
        .supervisor();
    let leaves = LEAVES.lock_or_recover();
    (root, who, [leaves[0], leaves[1], leaves[2]])
}

fn finish(root: HewLocalPidId) -> i64 {
    let _ = stop_local_supervisor(root);
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    let code = crate::exit_status::final_exit_code(0);
    crate::exit_status::reset_process_exit_status();
    code
}

fn a_taken_role_crash_while_the_group_is_held(held: Held) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(4);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    let (root, who, [a, x, _w]) = tree();
    let point = match held {
        Held::Take => Point::Take,
        Held::RoleTaken => Point::RoleTaken,
    };
    order::hold(point, who as usize);
    crash(x);
    order::wait_held(point);

    // `a` crashes, and its crash is ruled, while the dispatch holds the
    // group; its end waits until the group goes on.
    let a_id = id_of(a);
    order::hold(Point::ActorEnd, a_id);
    crash(a);
    order::wait_held(Point::ActorEnd);
    order::release(point);
    order::release(Point::ActorEnd);

    assert_eq!(
        settled(root, 6),
        (false, Some(1)),
        "(gave up, restarts charged): the crash joined the group"
    );
    assert_eq!(finish(root), 0, "every crash was recovered");
}

#[test]
fn a_taken_role_crash_ruled_at_the_take_joins_the_group() {
    a_taken_role_crash_while_the_group_is_held(Held::Take);
}

#[test]
fn a_taken_role_crash_ruled_while_a_pass_holds_the_group_joins_it() {
    a_taken_role_crash_while_the_group_is_held(Held::RoleTaken);
}

#[test]
fn a_replacement_crash_after_the_rebuild_begins_is_charged() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(4);
    let _hooks = order::Reset::install();
    crate::exit_status::reset_process_exit_status();
    let (root, who, [_a, x, _w]) = tree();
    // Every incarnation the group took has ended and no longer counts as
    // taken; the group then builds the replacements and is held while it
    // still owns them.
    order::hold(Point::Rebuild, who as usize);
    crash(x);
    order::wait_held(Point::Rebuild);
    order::hold(Point::Built, who as usize);
    order::release(Point::Rebuild);
    order::wait_held(Point::Built);
    let replacement = LEAVES.lock_or_recover()[3];
    let replacement_id = id_of(replacement);
    order::hold(Point::ActorEnd, replacement_id);
    crash(replacement);
    order::wait_held(Point::ActorEnd);
    order::release(Point::Built);
    order::release(Point::ActorEnd);

    // Recovered, the crash would restart the group and start three more.
    assert!(
        settled(root, 9).0,
        "the replacement's crash was charged, and the budget gave up"
    );
    assert_eq!(finish(root), 1, "the replacement's crash was not recovered");
}
