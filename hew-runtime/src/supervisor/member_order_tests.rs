//! Set-member starts beside the rest of their supervisor. A member's `init`
//! holds only its set's reservation: other starts, the supervisor's turns
//! and its restarts go on meanwhile. Only the member's publication joins the
//! serialized section that initial construction and group restarts hold.
//!
//! The tree is a supervisor over `named`, a declared counter, and `m`, a
//! temporary set. A gated member's `init` returns only once its test opens
//! the gate; a quick member's returns at once.

use super::order_hooks::{self as order, Point};
use super::test_tree::build_native;
use super::*;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::wake::blocking::Readiness;
use std::sync::atomic::AtomicUsize;

const NAMED: usize = 0;
const MEMBER: usize = 1;
/// The set's declaration index.
const SET: u32 = 1;

/// The message that crashes a counter.
const FAIL: i32 = 1;

/// Every incarnation built for each role, the latest last.
static BUILT: Mutex<[Vec<HewLocalPidId>; 2]> = Mutex::new([const { Vec::new() }; 2]);
static BUILT_MOVED: Condvar = Condvar::new();
/// How many counters were constructed, also those refused publication.
static CONSTRUCTED: AtomicUsize = AtomicUsize::new(0);
/// How many counter states were released.
static RELEASED: AtomicUsize = AtomicUsize::new(0);
/// Whether a gated member's `init` may return.
static OPEN: AtomicBool = AtomicBool::new(false);

fn built(role: usize) -> usize {
    BUILT.lock_or_recover()[role].len()
}

/// Wait until `role` has been built `count` times.
fn wait_built(role: usize, count: usize) {
    let short = |built: &mut [Vec<HewLocalPidId>; 2]| built[role].len() < count;
    drop(
        BUILT_MOVED
            .wait_while(BUILT.lock_or_recover(), short)
            .unwrap_or_else(std::sync::PoisonError::into_inner),
    );
}

fn latest(role: usize) -> HewLocalPidId {
    *BUILT.lock_or_recover()[role]
        .last()
        .expect("the role was built")
}

fn record(role: usize, token: HewLocalPidId) {
    BUILT.lock_or_recover()[role].push(token);
    BUILT_MOVED.notify_all();
}

unsafe extern "C-unwind" fn counter_dispatch(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if msg_type == FAIL {
        crate::actor::hew_panic();
    }
    ptr::null_mut()
}

unsafe extern "C" fn release_state(_state: *mut c_void) {
    RELEASED.fetch_add(1, Ordering::AcqRel);
}

/// Build one published native counter, as a compiled constructor does,
/// within the construction `state` that runs it. `None` when that was
/// cancelled before the publication, which rolls the actor back.
///
/// # Safety
/// `state` is the invocation's live state.
unsafe fn build_counter(state: *mut HewCoroState) -> Option<HewLocalPidId> {
    // SAFETY: the callbacks and the fresh one-byte state obey the native
    // construction ABI, and the invocation keeps `state` live.
    unsafe {
        let token = build_native(state, counter_dispatch, release_state, |_| {
            CONSTRUCTED.fetch_add(1, Ordering::AcqRel);
        });
        if token.is_none() {
            assert_ne!(coro_state::hew_coro_state_is_cancelled(state), 0);
        }
        token
    }
}

/// Build a counter for `role` and end the construction with it, or with the
/// cancellation that refused it.
///
/// # Safety
/// `state` and `result` are the invocation's live state and output slot.
unsafe fn finish_counter(role: usize, result: *mut HewLocalPidId, state: *mut HewCoroState) {
    // SAFETY: forwarded from this function's contract.
    unsafe {
        let code = if let Some(token) = build_counter(state) {
            record(role, token);
            *result = token;
            0
        } else {
            coro_state::hew_coro_state_cancel_code(state)
        };
        coro_state::hew_coro_state_finish(state, code);
    }
}

/// `named`'s constructor: it builds its counter at once.
unsafe extern "C-unwind" fn spawn_named(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: the invocation lends its output slot and state, and transfers
    // one owner handle.
    unsafe {
        finish_counter(NAMED, result, state);
        local_handles::hew_actor_handle_release(owner);
    }
    ptr::null_mut()
}

/// A quick member's constructor: it builds its counter at once.
unsafe extern "C-unwind" fn spawn_quick(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    // SAFETY: as for `spawn_named`.
    unsafe {
        finish_counter(MEMBER, result, state);
        local_handles::hew_actor_handle_release(owner);
    }
    ptr::null_mut()
}

/// A gated member's suspended `init`.
#[repr(C)]
struct Gated {
    prefix: crate::cont::CoroFramePrefix,
    owner: HewLocalPidId,
    result: *mut HewLocalPidId,
    state: *mut HewCoroState,
}

unsafe extern "C-unwind" fn resume_gated(frame: *mut c_void) {
    // SAFETY: the invocation exclusively resumes this frame and keeps its
    // state and output slot live.
    unsafe {
        let frame = &mut *frame.cast::<Gated>();
        if coro_state::hew_coro_state_is_cancelled(frame.state) != 0 {
            frame.prefix.resume = None;
            let code = coro_state::hew_coro_state_cancel_code(frame.state);
            coro_state::hew_coro_state_finish(frame.state, code);
            return;
        }
        if !OPEN.load(Ordering::Acquire) {
            return;
        }
        frame.prefix.resume = None;
        finish_counter(MEMBER, frame.result, frame.state);
    }
}

unsafe extern "C-unwind" fn destroy_gated(frame: *mut c_void) {
    // SAFETY: final suspension transferred the unique frame here.
    let frame = unsafe { Box::from_raw(frame.cast::<Gated>()) };
    local_handles::hew_actor_handle_release(frame.owner);
}

unsafe extern "C-unwind" fn spawn_gated(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let frame = Box::into_raw(Box::new(Gated {
        prefix: crate::cont::CoroFramePrefix {
            resume: Some(resume_gated),
            destroy: Some(destroy_gated),
        },
        owner,
        result,
        state,
    }))
    .cast();
    // SAFETY: the frame is fresh and the invocation keeps its slots live.
    unsafe { resume_gated(frame) };
    frame
}

/// A member whose `init` starts a quick member of its own set, then builds
/// its counter.
unsafe extern "C-unwind" fn spawn_nesting(
    owner: HewLocalPidId,
    _config: *const c_void,
    result: *mut HewLocalPidId,
    _fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    let inner = Start::new(local_handles::hew_actor_handle_retain(owner), spawn_quick);
    assert!(inner.poll(), "a start from a member's init completes");
    let (outcome, token) = inner.take();
    assert_eq!(outcome, 0, "the inner start reports Started");
    local_handles::hew_actor_handle_release(token);
    // SAFETY: as for `spawn_named`.
    unsafe { spawn_quick(owner, ptr::null(), result, ptr::null_mut(), state) }
}

/// One member start, polled by its test.
struct Start {
    op: *mut HewMemberStart,
    ready: Arc<Readiness>,
}

// SAFETY: one thread polls the operation at a time.
unsafe impl Send for Start {}

impl Start {
    /// Start a member of the set, transferring `owner`.
    fn new(owner: HewLocalPidId, spawn: HewNativeChildSpawnFn) -> Self {
        let (ready, waker) = Readiness::new();
        // SAFETY: a temporary member has no keys; the operation retains the
        // descriptor.
        let op = unsafe {
            member::hew_supervisor_member_new(
                owner,
                SET,
                spawn,
                ptr::null_mut(),
                None,
                waker.descriptor(),
                ptr::null(),
            )
        };
        assert!(!op.is_null());
        Self { op, ready }
    }

    /// Advance the start; whether it is final.
    fn poll(&self) -> bool {
        // SAFETY: this test is the operation's only poller.
        unsafe { member::hew_supervisor_member_poll(self.op, 0) == 1 }
    }

    /// Poll once on behalf of a cancelled caller; whether it is final.
    fn poll_cancelled(&self) -> bool {
        // SAFETY: this test is the operation's only poller.
        unsafe {
            member::hew_supervisor_member_poll(self.op, crate::fault::HEW_FAULT_CANCELLED) == 1
        }
    }

    /// Poll until final, waiting for a wake between polls.
    fn finish(&self) {
        while !self.poll() {
            self.ready.wait();
        }
    }

    /// The outcome and handle of a final start.
    fn take(self) -> (c_int, HewLocalPidId) {
        let mut token = HewLocalPidId::INVALID;
        let mut info = ptr::null();
        // SAFETY: the operation is final and the slots are writable.
        unsafe {
            let outcome =
                member::hew_supervisor_member_take(self.op, &raw mut token, &raw mut info);
            member::hew_supervisor_member_free(self.op);
            (outcome, token)
        }
    }
}

fn role_of(
    role_kind: c_int,
    rank: u32,
    spawn: Option<HewNativeChildSpawnFn>,
) -> HewNativeChildSpec {
    HewNativeChildSpec {
        restart_policy: if role_kind == ROLE_KIND_SET {
            RESTART_TEMPORARY
        } else {
            RESTART_PERMANENT
        },
        role_kind,
        spawn,
        initial_count: if role_kind == ROLE_KIND_SET { -1 } else { 0 },
        unbounded: 0,
        member_max: if role_kind == ROLE_KIND_SET { 4 } else { 0 },
        name: ptr::null(),
        // No `stop:` clause, as a program without one declares.
        stop_ns: -1,
        startup_rank: rank,
        dispatch: None,
        backoff_initial_ns: 0,
        backoff_maximum_ns: 0,
    }
}

/// The tree each test starts from.
struct Tree {
    owner: HewLocalPidId,
    sup: *mut HewSupervisor,
}

impl Tree {
    fn spawn(strategy: c_int) -> Self {
        Self::spawn_with(strategy, spawn_named)
    }

    /// A tree whose `named` role is built by `named`.
    fn spawn_with(strategy: c_int, named: HewNativeChildSpawnFn) -> Self {
        Self::spawn_sized(strategy, named, 4)
    }

    /// One whose set takes up to `max` members.
    fn spawn_sized(strategy: c_int, named: HewNativeChildSpawnFn, max: i64) -> Self {
        *BUILT.lock_or_recover() = [const { Vec::new() }; 2];
        RELEASED.store(0, Ordering::Release);
        CONSTRUCTED.store(0, Ordering::Release);
        OPEN.store(false, Ordering::Release);
        let roles = [
            role_of(ROLE_KIND_ACTOR, 0, Some(named)),
            HewNativeChildSpec {
                member_max: max,
                ..role_of(ROLE_KIND_SET, 1, None)
            },
        ];
        let mut fault = ptr::null_mut();
        // SAFETY: the descriptors are readable for the call and no config is
        // transferred.
        let owner = unsafe {
            native::native_spawn_for_test(
                strategy,
                5,
                60_000_000_000,
                ptr::null_mut(),
                None,
                roles.as_ptr(),
                roles.len(),
                &raw mut fault,
            )
        };
        assert!(fault.is_null());
        let sup = local_handles::pin_current_supervisor(owner)
            .expect("the tree is live")
            .supervisor();
        Self { owner, sup }
    }

    fn start(&self, spawn: HewNativeChildSpawnFn) -> Start {
        Start::new(local_handles::hew_actor_handle_retain(self.owner), spawn)
    }

    fn members(&self) -> i64 {
        member::hew_supervisor_children_len(self.owner, SET)
    }

    /// The actor ids of the set's members, in the set's order.
    fn member_ids(&self) -> Vec<u64> {
        // SAFETY: the tree is live until `stop`.
        let roster = unsafe { &(*self.sup).roster }.lock_or_recover();
        roster.declarations[SET as usize]
            .slots
            .values()
            .filter_map(|slot| roster.children.get(*slot).copied())
            .filter(|actor| !actor.is_null())
            // SAFETY: the roster holds its occupants.
            .map(|actor| unsafe { (*actor).id })
            .collect()
    }

    fn stop(self) {
        let ended = local_handles::current_supervisor_completion(self.owner);
        // A stop the test began can have freed the tree already.
        hew_supervisor_stop_native(self.owner);
        // A restart under way finishes before the stop takes effect.
        spin_until("the tree stops", || {
            ended.as_ref().is_none_or(|ended| ended.is_finished())
        });
        local_handles::wait_for_current_supervisor_teardowns();
        local_handles::hew_actor_handle_release(self.owner);
    }
}

fn fail(actor: HewLocalPidId) {
    let pin = crate::lifetime::live_actors::pin_actor(actor).expect("the actor is live");
    // SAFETY: the pin keeps the actor live for the send.
    unsafe { crate::actor::hew_actor_send(pin.as_ptr(), FAIL, ptr::null_mut(), 0) };
}

fn actor_id(actor: HewLocalPidId) -> u64 {
    crate::lifetime::live_actors::pin_actor(actor)
        .expect("the actor is live")
        .actor()
        .id
}

fn is_live(actor: HewLocalPidId) -> bool {
    crate::lifetime::live_actors::pin_actor(actor).is_some()
}

/// Yield until `done` holds. Only a missed wake reaches the deadline, which
/// fails the test instead of hanging it.
fn spin_until(what: &str, mut done: impl FnMut() -> bool) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_mins(1);
    while !done() {
        assert!(std::time::Instant::now() < deadline, "{what} within 60 s");
        std::thread::yield_now();
    }
}

/// Wait until every counter constructed so far has been released.
fn wait_all_released() {
    let all = CONSTRUCTED.load(Ordering::Acquire);
    while RELEASED.load(Ordering::Acquire) < all {
        std::thread::yield_now();
    }
    assert_eq!(RELEASED.load(Ordering::Acquire), all);
}

/// (e) While one member's `init` waits, another member starts and a crashed
/// declared sibling is restarted.
#[test]
fn a_waiting_member_init_holds_neither_starts_nor_restarts() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ONE);
    let slow = tree.start(spawn_gated);
    assert!(!slow.poll(), "the gated init waits");

    let quick = tree.start(spawn_quick);
    assert!(
        quick.poll(),
        "a second start does not wait for the first init"
    );
    let (outcome, quick_token) = quick.take();
    assert_eq!(outcome, 0);
    assert_eq!(tree.members(), 1);

    fail(latest(NAMED));
    wait_built(NAMED, 2);
    assert!(!slow.poll(), "the restart did not wait for the gated init");

    OPEN.store(true, Ordering::Release);
    slow.finish();
    let (outcome, slow_token) = slow.take();
    assert_eq!(outcome, 0);
    assert_eq!(tree.members(), 2);
    local_handles::hew_actor_handle_release(quick_token);
    local_handles::hew_actor_handle_release(slow_token);
    tree.stop();
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

/// Starting a member takes the same work in a large set as in a small one.
#[test]
fn a_start_does_not_look_at_the_other_members() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let tree = Tree::spawn_sized(STRATEGY_ONE_FOR_ONE, spawn_named, 200);
    let start = || {
        crate::supervision::LOOKS.set(0);
        let start = tree.start(spawn_quick);
        assert!(start.poll(), "a quick start does not wait");
        let (outcome, token) = start.take();
        assert_eq!(outcome, 0);
        local_handles::hew_actor_handle_release(token);
        crate::supervision::LOOKS.get()
    };
    let costs: Vec<_> = (0..200).map(|_| start()).collect();
    assert_eq!(costs[199], costs[1]);
    assert_eq!(tree.members(), 200);

    let refused = tree.start(spawn_quick);
    assert!(refused.poll());
    let (outcome, _) = refused.take();
    assert_eq!(outcome, 1, "the set is full");
    tree.stop();
    wait_all_released();
}

/// (a) A stop that arrives after a member's `init` returned and before its
/// publication stops the initialized actor, which releases its state once.
#[test]
fn a_stop_between_init_and_publication_stops_the_built_member() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ONE);
    let who = tree.sup as usize;
    OPEN.store(true, Ordering::Release);
    order::hold(Point::MemberBuilt, who);
    let start = tree.start(spawn_quick);
    std::thread::scope(|scope| {
        let poller = scope.spawn(|| {
            start.finish();
            start
        });
        order::wait_held(Point::MemberBuilt);
        let member = latest(MEMBER);
        assert!(is_live(member), "init returned an actor");
        // SAFETY: the reservation keeps the supervisor live.
        teardown::request_supervisor_shutdown(tree.sup);
        order::release(Point::MemberBuilt);
        let (outcome, token) = poller.join().expect("poller").take();
        assert_eq!(
            outcome, 5,
            "a temporary member that took its keys reports Stopping(None)"
        );
        assert_eq!(token, HewLocalPidId::INVALID);
    });
    assert_eq!(tree.members(), 0, "the member was never published");
    tree.stop();
    wait_all_released();
    assert_eq!(
        RELEASED.load(Ordering::Acquire),
        2,
        "named and the member, once each"
    );
    crate::exit_status::reset_process_exit_status();
}

/// Where a group restart meets a member's `init`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum GroupMeets {
    /// The member is published before the group restart begins.
    PublishedBefore,
    /// The member's `init` returns while the group builds its replacements.
    InitReturnsDuring,
    /// The member's `init` returns after the group restart finished.
    InitReturnsAfter,
}

/// (b) A group restart and a member start: the member ends in the old group
/// and stopped, or in the new group and live, never both or neither.
fn group_restart_meets_a_member(meets: GroupMeets) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let who = tree.sup as usize;
    let start = tree.start(spawn_gated);
    assert!(!start.poll());
    if meets == GroupMeets::PublishedBefore {
        OPEN.store(true, Ordering::Release);
        start.finish();
    }
    if meets == GroupMeets::InitReturnsDuring {
        order::hold(Point::Constructing, who);
    }
    fail(latest(NAMED));
    match meets {
        GroupMeets::PublishedBefore | GroupMeets::InitReturnsAfter => wait_built(NAMED, 2),
        GroupMeets::InitReturnsDuring => {
            order::wait_held(Point::Constructing);
            OPEN.store(true, Ordering::Release);
            assert!(!start.poll(), "publication waits for the group");
            assert_eq!(tree.members(), 0);
            order::release(Point::Constructing);
        }
    }
    if meets != GroupMeets::PublishedBefore {
        OPEN.store(true, Ordering::Release);
        start.finish();
    }
    let (outcome, token) = start.take();
    assert_eq!(outcome, 0, "{meets:?}");
    let member = latest(MEMBER);
    if meets == GroupMeets::PublishedBefore {
        // The group stopped the temporary member and did not bring it back.
        wait_built(NAMED, 2);
        while is_live(member) {
            std::thread::yield_now();
        }
        while tree.members() != 0 {
            std::thread::yield_now();
        }
    } else {
        assert!(
            is_live(member),
            "{meets:?}: the member joined the new group"
        );
        assert_eq!(tree.members(), 1, "{meets:?}");
        assert_eq!(tree.member_ids(), vec![actor_id(member)]);
    }
    assert_eq!(built(NAMED), 2, "{meets:?}: one group restart");
    assert_eq!(built(MEMBER), 1, "{meets:?}: one member, built once");
    local_handles::hew_actor_handle_release(token);
    tree.stop();
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn a_member_published_before_a_group_restart_is_stopped_with_the_old_group() {
    group_restart_meets_a_member(GroupMeets::PublishedBefore);
}

#[test]
fn a_member_whose_init_returns_during_a_group_restart_joins_the_new_group() {
    group_restart_meets_a_member(GroupMeets::InitReturnsDuring);
}

#[test]
fn a_member_whose_init_returns_after_a_group_restart_joins_the_new_group() {
    group_restart_meets_a_member(GroupMeets::InitReturnsAfter);
}

/// (c) Two members whose `init` returned while a group restart held
/// publication are published one at a time, in the order their starts
/// resume, which is their order in the set and the reverse of their stop.
#[test]
fn members_built_together_publish_in_the_order_their_starts_resume() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let who = tree.sup as usize;
    let first = tree.start(spawn_gated);
    let second = tree.start(spawn_gated);
    assert!(!first.poll());
    assert!(!second.poll());
    order::hold(Point::Constructing, who);
    fail(latest(NAMED));
    order::wait_held(Point::Constructing);
    OPEN.store(true, Ordering::Release);
    assert!(!first.poll());
    assert!(!second.poll());
    let [first_built, second_built] = {
        let built = BUILT.lock_or_recover();
        [built[MEMBER][0], built[MEMBER][1]]
    };
    order::release(Point::Constructing);
    second.finish();
    first.finish();
    let (first_outcome, first_token) = first.take();
    let (second_outcome, second_token) = second.take();
    assert_eq!((first_outcome, second_outcome), (0, 0));
    assert_eq!(
        tree.member_ids(),
        vec![actor_id(second_built), actor_id(first_built)],
        "the start that resumed first is published first"
    );
    local_handles::hew_actor_handle_release(first_token);
    local_handles::hew_actor_handle_release(second_token);
    tree.stop();
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

/// (d) A member's `init` that starts another member of its own set
/// completes, and so does the start it made.
#[test]
fn a_member_init_starts_a_member_of_its_own_set() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ONE);
    let outer = tree.start(spawn_nesting);
    outer.finish();
    let (outcome, token) = outer.take();
    assert_eq!(outcome, 0);
    assert_eq!(tree.members(), 2);
    let [inner, outer] = {
        let built = BUILT.lock_or_recover();
        [built[MEMBER][0], built[MEMBER][1]]
    };
    assert_eq!(tree.member_ids(), vec![actor_id(inner), actor_id(outer)]);
    local_handles::hew_actor_handle_release(token);
    tree.stop();
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

/// What ends a start parked behind a group restart.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ParkedEnd {
    /// The supervisor is stopped.
    Stop,
    /// The supervisor is terminated.
    Terminate,
    /// The caller waiting for the start is cancelled.
    Cancel,
}

/// A member whose `init` returned waits to publish behind a group restart
/// that still waits on a sibling's stop. Its start no longer has a member
/// cancellation registered, so a stop reaches it only through the
/// supervisor's start wake, and its reservation holds the teardown until it
/// answers. Each end answers the start, ends the built member through its own
/// stop or, for a terminate, without it, which releases its state once, and
/// lets the teardown finish.
fn a_start_parked_behind_a_group_restart(end: ParkedEnd) {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let published = tree.start(spawn_quick);
    published.finish();
    let (outcome, sibling_token) = published.take();
    assert_eq!(outcome, 0);
    let sibling = actor_id(sibling_token);
    order::hold(
        Point::ActorEnd,
        usize::try_from(sibling).expect("an actor id fits"),
    );

    let parked = tree.start(spawn_gated);
    assert!(!parked.poll(), "the gated init waits");
    fail(latest(NAMED));
    // The group restart is stopping the published sibling.
    order::wait_held(Point::ActorEnd);
    OPEN.store(true, Ordering::Release);
    assert!(!parked.poll(), "publication waits for the group restart");
    assert_eq!(built(MEMBER), 2, "the parked member was built");
    let built_member = latest(MEMBER);
    let completion = crate::lifetime::live_actors::pin_actor(built_member)
        .and_then(|pin| pin.actor().native_completion().cloned())
        .expect("the built member is live");
    let starts_left = local_handles::pin_current_supervisor(tree.owner)
        .expect("the tree is live")
        .control()
        .member_starts_len();
    assert_eq!(
        starts_left, 0,
        "a built member no longer registers a cancellation"
    );

    let outcome = std::thread::scope(|scope| {
        let answered = match end {
            ParkedEnd::Stop | ParkedEnd::Terminate => {
                if end == ParkedEnd::Terminate {
                    hew_supervisor_terminate_native(tree.owner);
                } else {
                    teardown::request_supervisor_shutdown(tree.sup);
                }
                scope.spawn(|| {
                    parked.finish();
                    parked
                })
            }
            ParkedEnd::Cancel => {
                assert!(
                    parked.poll_cancelled(),
                    "a cancelled caller is answered at once"
                );
                scope.spawn(|| parked)
            }
        };
        let parked = answered.join().expect("poller");
        let (outcome, token) = parked.take();
        assert_eq!(
            token,
            HewLocalPidId::INVALID,
            "{end:?}: nothing was published"
        );
        outcome
    });
    let expected = match end {
        ParkedEnd::Stop | ParkedEnd::Terminate => 5,
        ParkedEnd::Cancel => 4,
    };
    assert_eq!(outcome, expected, "{end:?}");
    order::release(Point::ActorEnd);
    spin_until("the built member ends", || !is_live(built_member));
    assert_eq!(
        completion.cause(),
        Some(if end == ParkedEnd::Terminate {
            crate::actor_native::EndCause::Terminate
        } else {
            crate::actor_native::EndCause::Stop
        }),
        "{end:?}: how the built member ended"
    );
    local_handles::hew_actor_handle_release(sibling_token);
    tree.stop();
    wait_all_released();
    assert_eq!(
        RELEASED.load(Ordering::Acquire),
        built(NAMED) + built(MEMBER),
        "{end:?}: every counter, the parked member's included, released once"
    );
    crate::exit_status::reset_process_exit_status();
}

#[test]
fn a_stop_answers_a_start_parked_behind_a_group_restart() {
    a_start_parked_behind_a_group_restart(ParkedEnd::Stop);
}

#[test]
fn a_terminate_answers_a_start_parked_behind_a_group_restart() {
    a_start_parked_behind_a_group_restart(ParkedEnd::Terminate);
}

#[test]
fn a_cancelled_caller_answers_a_start_parked_behind_a_group_restart() {
    a_start_parked_behind_a_group_restart(ParkedEnd::Cancel);
}

/// A stop held behind a group restart refuses a start that waits behind the
/// same restart: the member never joins a set whose supervisor is stopping.
#[test]
fn a_held_stop_refuses_the_start_parked_behind_the_same_restart() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let published = tree.start(spawn_quick);
    published.finish();
    let (outcome, sibling_token) = published.take();
    assert_eq!(outcome, 0);
    order::hold(
        Point::ActorEnd,
        usize::try_from(actor_id(sibling_token)).expect("an actor id fits"),
    );
    let parked = tree.start(spawn_gated);
    assert!(!parked.poll(), "the gated init waits");
    fail(latest(NAMED));
    order::wait_held(Point::ActorEnd);
    OPEN.store(true, Ordering::Release);
    assert!(!parked.poll(), "publication waits for the group restart");

    hew_supervisor_stop_native(tree.owner);
    order::release(Point::ActorEnd);
    parked.finish();
    let (outcome, token) = parked.take();
    assert_eq!(outcome, 5, "the start reports Stopping(None)");
    assert_eq!(token, HewLocalPidId::INVALID);
    local_handles::hew_actor_handle_release(sibling_token);
    tree.stop();
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

/// An embedder tears its runtime down without the program's end: it stops
/// each actor itself. A `permanent` child stopped that way is not built again.
#[test]
fn a_runtime_torn_down_by_its_embedder_restarts_nothing() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ONE);

    assert!(crate::shutdown::stop_remaining_actors());
    spin_until("the program is quiet", crate::scheduler::drain_is_idle);
    assert_eq!(built(NAMED), 1, "nothing builds a stopped child again");

    tree.stop();
    wait_all_released();
}

/// A stop waits on a held reservation and on a runtime call's pin. While the
/// call holds its pin the program is not stuck; the pin's release leaves only
/// the reservation, so whatever judges the stall has to look again.
#[test]
fn a_calls_pin_released_beside_a_held_reservation_raises_an_edge() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let control = local_handles::current_supervisor_control_for_raw(tree.owner, tree.sup)
        .expect("the tree has a control");
    let held = tree.start(spawn_gated);
    assert!(!held.poll(), "the gated init waits");
    let call = local_handles::pin_current_supervisor(tree.owner).expect("a live tree");

    crate::supervisor::hew_supervisor_stop_native(tree.owner);
    spin_until("the stop waits on both pins", || {
        control.is_closing() && crate::scheduler::drain_is_idle()
    });
    let edge = crate::program_end::EdgeSample::take();
    drop(call);
    assert!(!edge.is_current(), "the release raises an edge");
    drop(edge);

    held.finish();
    let _ = held.take();
    local_handles::wait_for_current_supervisor_teardowns();
    local_handles::hew_actor_handle_release(tree.owner);
}

/// A start whose poller does not come back keeps its set's reservation, and
/// with it a pin on the supervisor, past the call that took it. A stop then
/// waits for that pin, which only the start's next poll releases: with
/// nothing else able to move, the program is stuck, and the stall is found.
#[test]
fn a_stop_waiting_on_a_held_reservation_is_not_progress() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let control = local_handles::current_supervisor_control_for_raw(tree.owner, tree.sup)
        .expect("the tree has a control");
    let held = tree.start(spawn_gated);
    assert!(!held.poll(), "the gated init waits");

    crate::supervisor::hew_supervisor_stop_native(tree.owner);
    // Only the start's poller releases its reservation, so once the stop has
    // come to wait for it nothing can move.
    spin_until("a stop stuck on the reservation", || {
        control.is_closing() && control.has_pins() && !crate::shutdown::can_progress()
    });

    // The poller comes back: the cancelled init ends and the stop goes on.
    held.finish();
    let _ = held.take();
    local_handles::wait_for_current_supervisor_teardowns();
    local_handles::hew_actor_handle_release(tree.owner);
}
