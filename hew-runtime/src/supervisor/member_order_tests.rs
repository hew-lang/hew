//! Set-member starts beside the rest of their supervisor. A member's `init`
//! holds only its set's reservation: other starts, the supervisor's turns
//! and its restarts go on meanwhile. Only the member's publication joins the
//! serialized section that initial construction and group restarts hold.
//!
//! The tree is a supervisor over `named`, a declared counter, and `m`, a
//! temporary set. A gated member's `init` returns only once its test opens
//! the gate; a quick member's returns at once.

use super::escalation_order_tests::is_idle;
use super::order_hooks::{self as order, Point};
use super::*;
use crate::coro_state::{self, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::wake::blocking::Readiness;

const NAMED: usize = 0;
const MEMBER: usize = 1;
/// The set's declaration index.
const SET: u32 = 1;

/// The message that crashes a counter.
const FAIL: i32 = 1;

/// Every incarnation built for each role, the latest last.
static BUILT: Mutex<[Vec<HewLocalPidId>; 2]> = Mutex::new([const { Vec::new() }; 2]);
static BUILT_MOVED: Condvar = Condvar::new();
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

unsafe extern "C-unwind" fn clone_state(_state: *const c_void) -> *mut c_void {
    crate::mem::buf_alloc(1)
}

/// Build one published native counter, as a compiled constructor does,
/// within the construction `state` that runs it.
///
/// # Safety
/// `state` is the invocation's live state.
unsafe fn build_counter(state: *mut HewCoroState) -> HewLocalPidId {
    let mut fault = ptr::null_mut();
    // SAFETY: the callbacks and the fresh one-byte state obey the native
    // construction ABI, and the invocation keeps `state` live.
    unsafe {
        let mut construction = std::mem::MaybeUninit::uninit();
        coro_state::hew_coro_state_init_construction(construction.as_mut_ptr(), state);
        let construction = construction.as_mut_ptr();
        let token = crate::actor::hew_actor_construct_native(
            crate::mem::buf_alloc(1),
            1,
            counter_dispatch,
            release_state,
            clone_state,
            None,
            0,
            0,
            0,
            0,
            None,
            None,
            &raw mut fault,
            None,
            0,
            None,
            ptr::null_mut(),
            construction,
            0,
            ptr::null(),
        );
        assert_eq!(
            crate::actor::hew_actor_publish_native(
                token,
                ptr::null(),
                0,
                construction,
                &raw mut fault
            ),
            0
        );
        coro_state::hew_coro_state_free(construction);
        assert!(fault.is_null());
        token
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
        let token = build_counter(state);
        record(NAMED, token);
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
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
        let token = build_counter(state);
        record(MEMBER, token);
        *result = token;
        local_handles::hew_actor_handle_release(owner);
        coro_state::hew_coro_state_finish(state, 0);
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
        let token = build_counter(frame.state);
        record(MEMBER, token);
        *frame.result = token;
        frame.prefix.resume = None;
        coro_state::hew_coro_state_finish(frame.state, 0);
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
        *BUILT.lock_or_recover() = [const { Vec::new() }; 2];
        RELEASED.store(0, Ordering::Release);
        OPEN.store(false, Ordering::Release);
        let roles = [
            role_of(ROLE_KIND_ACTOR, 0, Some(named)),
            role_of(ROLE_KIND_SET, 1, None),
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
            .iter()
            .filter_map(|&slot| roster.children.get(slot).copied())
            .filter(|actor| !actor.is_null())
            // SAFETY: the roster holds its occupants.
            .map(|actor| unsafe { (*actor).id })
            .collect()
    }

    fn stop(self) {
        // SAFETY: the tree is live and this test owns its stop.
        unsafe { hew_supervisor_stop(self.sup) };
        crate::supervisor::lifecycle::tests::wait_for_published_stops();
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

/// Wait until every counter built so far has been released.
fn wait_all_released() {
    let all = built(NAMED) + built(MEMBER);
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
    /// The caller waiting for the start is cancelled.
    Cancel,
}

/// A member whose `init` returned waits to publish behind a group restart
/// that still waits on a sibling's stop. Its start no longer has a member
/// cancellation registered, so a stop reaches it only through the
/// supervisor's start wake, and its reservation holds the teardown until it
/// answers. Either end answers the start, stops the built member through
/// its own stop, which releases its state once, and lets the teardown
/// finish.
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
            ParkedEnd::Stop => {
                teardown::request_supervisor_shutdown(tree.sup);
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
        ParkedEnd::Stop => 5,
        ParkedEnd::Cancel => 4,
    };
    assert_eq!(outcome, expected, "{end:?}");
    order::release(Point::ActorEnd);
    spin_until("the built member ends", || !is_live(built_member));
    assert_eq!(
        completion.cause(),
        Some(crate::actor_native::EndCause::Stop),
        "{end:?}: the built member ran its own stop"
    );
    if matches!(end, ParkedEnd::Cancel) {
        // A stop that meets the rebuild refuses the replacement of `named`.
        spin_until("the group restart ends", || {
            // SAFETY: the tree runs until its stop below.
            built(NAMED) == 2 && unsafe { is_idle(tree.sup) }
        });
    }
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
fn a_cancelled_caller_answers_a_start_parked_behind_a_group_restart() {
    a_start_parked_behind_a_group_restart(ParkedEnd::Cancel);
}

/// A stop held behind a group restart refuses a parked start. The refusal
/// stands when the group ends and the held stop begins before the start has
/// answered: the member never joins the set.
#[test]
fn a_start_refused_by_a_held_stop_is_not_published_as_the_stop_begins() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    let _hooks = order::Reset::install();
    let tree = Tree::spawn(STRATEGY_ONE_FOR_ALL);
    let who = tree.sup as usize;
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
    order::hold(Point::StartRefused, who);
    order::hold(Point::HeldStopTaken, who);
    std::thread::scope(|scope| {
        let poller = scope.spawn(|| {
            parked.finish();
            parked
        });
        order::wait_held(Point::StartRefused);
        order::release(Point::ActorEnd);
        order::wait_held(Point::HeldStopTaken);
        order::release(Point::StartRefused);
        let (outcome, token) = poller.join().expect("poller").take();
        order::release(Point::HeldStopTaken);
        assert_eq!(outcome, 5, "the start reports Stopping(None)");
        assert_eq!(token, HewLocalPidId::INVALID);
    });
    local_handles::hew_actor_handle_release(sibling_token);
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    local_handles::hew_actor_handle_release(tree.owner);
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
}

/// The member start a replacement `named`'s `init` waits on, and how many
/// times that `init` found it still waiting.
static SELF_START: Mutex<Option<Start>> = Mutex::new(None);
static SELF_START_WAITS: AtomicUsize = AtomicUsize::new(0);

/// A replacement `named`'s suspended `init`, waiting on a member start of
/// its own supervisor.
#[repr(C)]
struct SelfStarting {
    prefix: crate::cont::CoroFramePrefix,
    owner: HewLocalPidId,
    result: *mut HewLocalPidId,
    state: *mut HewCoroState,
}

unsafe extern "C-unwind" fn resume_self_starting(frame: *mut c_void) {
    // SAFETY: the invocation exclusively resumes this frame and keeps its
    // state and output slot live.
    unsafe {
        let frame = &mut *frame.cast::<SelfStarting>();
        let mut start = SELF_START.lock_or_recover();
        let inner = start.as_ref().expect("the self-start exists");
        if coro_state::hew_coro_state_is_cancelled(frame.state) != 0 {
            assert!(
                inner.poll_cancelled(),
                "a cancelled init's start ends at once"
            );
            let (outcome, token) = start.take().expect("the self-start").take();
            assert_eq!(outcome, 4, "the self-start answers Cancelled");
            assert_eq!(token, HewLocalPidId::INVALID);
            frame.prefix.resume = None;
            let code = coro_state::hew_coro_state_cancel_code(frame.state);
            coro_state::hew_coro_state_finish(frame.state, code);
            return;
        }
        assert!(
            !inner.poll(),
            "a start from its own supervisor's restart cannot publish"
        );
        SELF_START_WAITS.fetch_add(1, Ordering::AcqRel);
    }
}

unsafe extern "C-unwind" fn destroy_self_starting(frame: *mut c_void) {
    // SAFETY: final suspension transferred the unique frame here.
    let frame = unsafe { Box::from_raw(frame.cast::<SelfStarting>()) };
    local_handles::hew_actor_handle_release(frame.owner);
}

/// `named`'s constructor: the first build is quick; a replacement's `init`
/// starts a member of its own supervisor and waits for it.
unsafe extern "C-unwind" fn spawn_named_self_starting(
    owner: HewLocalPidId,
    config: *const c_void,
    result: *mut HewLocalPidId,
    fault: *mut *mut HewFault,
    state: *mut HewCoroState,
) -> *mut c_void {
    if built(NAMED) == 0 {
        // SAFETY: forwarded from this constructor's contract.
        return unsafe { spawn_named(owner, config, result, fault, state) };
    }
    *SELF_START.lock_or_recover() = Some(Start::new(
        local_handles::hew_actor_handle_retain(owner),
        spawn_quick,
    ));
    let frame = Box::into_raw(Box::new(SelfStarting {
        prefix: crate::cont::CoroFramePrefix {
            resume: Some(resume_self_starting),
            destroy: Some(destroy_self_starting),
        },
        owner,
        result,
        state,
    }))
    .cast();
    // SAFETY: the frame is fresh and the invocation keeps its slots live.
    unsafe { resume_self_starting(frame) };
    frame
}

/// A stop that arrives after a replacement's self-start has begun waiting
/// does not wake it: the stop is held behind the restart, the restart waits
/// on the `init`, and the program's end counts the pending restart as able
/// to wake nothing, so it reports the stall. A terminate then cancels the
/// `init` and ends the wait.
#[test]
fn a_stop_after_a_restarts_self_start_waits_leaves_it_waiting() {
    let _rt = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::RealSchedulerForTest::install_with_workers(2);
    SELF_START_WAITS.store(0, Ordering::Release);
    let tree = Tree::spawn_with(STRATEGY_ONE_FOR_ONE, spawn_named_self_starting);
    fail(latest(NAMED));
    spin_until("the replacement's self-start waits", || {
        SELF_START_WAITS.load(Ordering::Acquire) > 0
    });
    // The init's first poll counts before its turn ends and marks the
    // restart as waiting in that turn.
    spin_until("the pending restart waits on the program", || {
        group_waits_on_program(tree.sup) && !crate::exit_status::has_waking_armed_restarts()
    });
    let woken_before = SELF_START
        .lock_or_recover()
        .as_ref()
        .expect("the self-start exists")
        .ready
        .is_pending();
    assert!(!woken_before, "nothing has woken the waiting self-start");

    hew_supervisor_stop_native(tree.owner);
    // SAFETY: the tree is live until it is terminated below.
    let held = unsafe { &(*tree.sup).roster }.lock_or_recover().stop_held;
    assert!(held.is_some(), "the stop is held behind the restart");
    spin_until("the stop's work runs", crate::scheduler::drain_is_idle);
    assert_eq!(
        SELF_START_WAITS.load(Ordering::Acquire),
        1,
        "the stop does not resume the waiting init"
    );
    let woken = SELF_START
        .lock_or_recover()
        .as_ref()
        .expect("the self-start still waits")
        .ready
        .is_pending();
    assert!(!woken, "the stop does not wake the waiting self-start");
    assert!(
        group_waits_on_program(tree.sup),
        "the supervisor's restart waits on the program"
    );
    assert!(
        !crate::exit_status::has_waking_armed_restarts(),
        "the program's end reports the pending restart as a stall"
    );

    // A terminate cuts the held stop's restart.
    hew_supervisor_terminate_native(tree.owner);
    spin_until("the terminate cancels the self-start", || {
        SELF_START.lock_or_recover().is_none()
    });
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    local_handles::hew_actor_handle_release(tree.owner);
    wait_all_released();
    crate::exit_status::reset_process_exit_status();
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

    let _ = crate::supervisor::lifecycle::hew_local_pid_supervisor_stop(tree.owner);
    spin_until("a stop waiting on the reservation", || {
        control.is_closing()
            && control.has_pins()
            && !crate::scheduler::worker_awake()
            && !crate::scheduler::has_runnable_work()
            && !crate::program_end::waking_parked()
    });
    assert!(
        !crate::shutdown::can_progress(),
        "only the start's poller releases its reservation"
    );

    // The poller comes back: the cancelled init ends and the stop goes on.
    held.finish();
    let _ = held.take();
    crate::supervisor::lifecycle::tests::wait_for_published_stops();
    local_handles::hew_actor_handle_release(tree.owner);
}
