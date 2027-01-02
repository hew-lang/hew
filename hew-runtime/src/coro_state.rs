//! Completion and cancellation boundary for checked native coroutines.
//!
//! The execution owner retains this object until the LLVM frame is destroyed.
//! Operations retain its independent wake target, never this object or a frame
//! address. Result and fault out-pointers remain owned by the invocation's
//! caller; publishing a terminal status follows initialization of those slots.

use crate::actor_native::wait_graph::Construction;
use crate::cancel_token::{
    cancel_observer_is_exclusive, cancel_token_reason, hew_cancel_observe, hew_cancel_token_cancel,
    hew_cancel_token_is_requested, hew_cancel_token_new_child, hew_cancel_token_release,
    hew_cancel_token_retain, hew_cancel_unobserve, HewCancelObserver, HewCancellationToken,
};
use crate::wake::{HewWaker, OwnedWaker};
use std::sync::atomic::{AtomicI32, AtomicU32, Ordering};
use std::sync::{Arc, OnceLock};

/// Private token reason identifying cancellation requested by the reader of an
/// actor stream. The source-facing failure remains `HEW_FAULT_CANCELLED`.
const ACTOR_STREAM_READER_CLOSED_REASON: i32 = i32::MIN + 1;

mod status;
pub use status::CoroStatus;

/// One local completion record, with the exact compiler-private C ABI.
#[repr(transparent)]
#[derive(Debug)]
pub struct HewCoroState {
    invocation: hew_cabi::coro::HewCoroInvocation,
}

/// A heap-allocated invocation record fused with its base [`InvocationContext`].
///
/// `state` sits at offset 0 so `*mut OwnedCoroState` and `*mut HewCoroState`
/// share the same address across the C ABI. While live, `state.invocation.context`
/// points to the inline `context` (or to the top of a lexical
/// `Box<InvocationContext>` stack whose bottom `previous` pointer points back
/// to the inline `context`).
///
/// Every `HEAP_ALLOCATED` state is created through [`allocate_owned`] and MUST
/// be released through [`hew_coro_state_free`].
#[repr(C)]
struct OwnedCoroState {
    state: HewCoroState,
    context: InvocationContext,
}

const _: () = {
    assert!(std::mem::offset_of!(OwnedCoroState, state) == 0);
};

/// Rarely populated per-invocation metadata kept out of line so ordinary
/// turns, tasks, and stackful waits avoid paying for actor-link, actor-stream,
/// and actor-construction storage.
#[derive(Debug, Default)]
struct InvocationRare {
    actor_link_target: Option<crate::monitor::HewNotificationTarget>,
    actor_stream: Option<ActorStreamBinding>,
    /// The actor construction this invocation belongs to.
    construction: Option<std::sync::Arc<Construction>>,
    /// Only the construction root restores the stage of its spawning caller.
    spawning_stage: Option<crate::actor_caller::DeliveryStage>,
    /// The supervisor adoption this invocation's actor waits for.
    adoption: Option<Adoption>,
}

/// Where an invocation stands toward a supervisor that adopts its actor.
#[derive(Debug)]
enum Adoption {
    /// A member start: the one actor it constructs is the member.
    Awaited(std::sync::Arc<crate::actor::AdoptionHold>),
    /// That member's construction: publication leaves its first turn to the
    /// adopting supervisor.
    Held(std::sync::Arc<crate::actor::AdoptionHold>),
}

/// Owned only at an execution or lexical cancellation boundary. Ordinary calls
/// borrow the suspended caller's context and keep their own completion record.
#[derive(Debug)]
pub(crate) struct InvocationContext {
    pub(crate) actor_turn: crate::lifetime::live_actors::ActorIncarnation,
    pub(crate) rc_owner: Option<std::sync::Arc<crate::rc::RcAllocations>>,
    pub(crate) value_owner: Option<crate::owned_value_budget::ValueOwner>,
    pub(crate) actor_message_type: i32,
    pub(crate) incoming: crate::call_metadata::DeliveryContext,
    pub(crate) trace: crate::tracing::HewTraceContext,
    pub(crate) actor_caller: crate::actor_caller::HewCallerStamp,
    pub(crate) request_deadline: crate::request_deadline::RequestDeadline,
    /// A wrapper's per-operation cap travels with the invocation across suspension.
    pub(crate) io_deadline: std::cell::Cell<crate::request_deadline::RequestDeadline>,
    budget: OnceLock<Arc<AtomicU32>>,
    waker: OwnedWaker,
    token: *mut HewCancellationToken,
    observer: *mut HewCancelObserver,
    previous: *mut InvocationContext,
    rare: Option<Box<InvocationRare>>,
    /// Whether only a wake of the operation it waits on resumes this
    /// invocation: a producer, which its consumer resumes after that wake, or
    /// a wait in an ordinary function, whose parked stack nothing else resumes.
    pub(crate) resumed_by_operation: bool,
    /// How many cleanups the code that runs in this invocation is inside: a
    /// release, a `close`, or a deferred region that waits. A turn's own code
    /// has the level of the turn's invocation. Its token can't tell the two
    /// apart, because a generator keeps the token of its first reader.
    pub(crate) cleanup_level: u32,
    /// Whether this turn gave way in its cleanup, which its next resume goes
    /// on with whatever was asked of the actor meanwhile.
    pub(crate) yielded_in_cleanup: std::cell::Cell<bool>,
    /// The traversal that started this release and continues when it returns,
    /// or null. A release may leave its last owners there.
    pub(crate) release_queue: *mut crate::release_walker::HewReleaseCursor,
}

impl InvocationContext {
    pub(crate) fn waker(&self) -> &OwnedWaker {
        &self.waker
    }

    pub(crate) fn actor_link_target(&self) -> Option<crate::monitor::HewNotificationTarget> {
        self.rare.as_ref().and_then(|rare| rare.actor_link_target)
    }

    pub(crate) fn set_actor_link_target(
        &mut self,
        target: Option<crate::monitor::HewNotificationTarget>,
    ) {
        if let Some(target) = target {
            self.rare.get_or_insert_with(Box::default).actor_link_target = Some(target);
        } else if let Some(rare) = &mut self.rare {
            rare.actor_link_target = None;
        }
    }

    pub(crate) fn actor_stream(&self) -> Option<&ActorStreamBinding> {
        self.rare
            .as_ref()
            .and_then(|rare| rare.actor_stream.as_ref())
    }

    pub(crate) fn construction(&self) -> Option<&std::sync::Arc<Construction>> {
        self.rare
            .as_ref()
            .and_then(|rare| rare.construction.as_ref())
    }

    pub(crate) fn set_construction(&mut self, construction: Option<std::sync::Arc<Construction>>) {
        if let Some(construction) = construction {
            self.rare.get_or_insert_with(Box::default).construction = Some(construction);
        } else if let Some(rare) = &mut self.rare {
            rare.construction = None;
        }
    }

    /// Leave the first turn of the one actor this invocation constructs to
    /// the supervisor that adopts it.
    pub(crate) fn await_adoption(&mut self, hold: std::sync::Arc<crate::actor::AdoptionHold>) {
        self.rare.get_or_insert_with(Box::default).adoption = Some(Adoption::Awaited(hold));
    }

    /// The hold a publication from this construction leaves its actor under.
    pub(crate) fn adoption_hold(&self) -> Option<&std::sync::Arc<crate::actor::AdoptionHold>> {
        match self.rare.as_ref()?.adoption.as_ref()? {
            Adoption::Held(hold) => Some(hold),
            Adoption::Awaited(_) => None,
        }
    }

    fn copy_inherited_rare(&mut self, parent: &Self) {
        let Some(parent_rare) = &parent.rare else {
            return;
        };
        if parent_rare.construction.is_some() || parent_rare.actor_link_target.is_some() {
            let rare = self.rare.get_or_insert_with(Box::default);
            rare.construction.clone_from(&parent_rare.construction);
            rare.actor_link_target = parent_rare.actor_link_target;
        }
    }

    fn shared_budget(&self) -> &Arc<AtomicU32> {
        self.budget
            .get_or_init(|| crate::recycle::arc(&BUDGETS, AtomicU32::new(0)))
    }
}

/// Rebind a provider-frozen invocation after checked destination adoption.
/// # Safety
/// Execution and teardown are excluded for this invocation and borrowed context.
pub(crate) unsafe fn rebind_value_owner(
    state: *mut HewCoroState,
    owner: Option<crate::owned_value_budget::ValueOwner>,
    binding: Option<crate::owned_value_budget::transfer::DestinationBinding>,
) {
    // SAFETY: the transferring provider exclusively freezes the live context.
    let execution = unsafe { &mut *(*state).invocation.context.cast::<InvocationContext>() };
    execution.value_owner = owner;
    if let Some(binding) = binding {
        execution.actor_turn = binding.actor_turn;
        execution.rc_owner = binding.rc_owner;
    }
}

/// Bind an owned producer to the turn of the consumer that polls it now.
/// # Safety
/// The caller exclusively owns the suspended producer, and its consumer is
/// live throughout this call.
pub(crate) unsafe fn rebind_consumer(state: *mut HewCoroState, consumer: *const HewCoroState) {
    // SAFETY: the caller holds both invocations as its contract states.
    unsafe {
        // What a deferred region reads runs to its end.
        let shielded = suppressed(consumer);
        let consumer = (*consumer).execution();
        let execution = (*state).execution_mut();
        execution.actor_turn = consumer.actor_turn;
        execution.actor_message_type = consumer.actor_message_type;
        execution.request_deadline = consumer.request_deadline;
        execution.set_construction(consumer.construction().cloned());
        execution.resumed_by_operation = true;
        let token = if shielded {
            std::ptr::null_mut()
        } else {
            consumer.token
        };
        rebind_reader(state, token, consumer.cleanup_level);
    }
}

/// Put a suspended producer below the cancellation of the code that reads it
/// now, at its cleanup level. An earlier reader's cancellation, or the deadline
/// of a scope it read in, no longer concerns the body.
/// # Safety
/// The caller exclusively owns the producer, whose base token is its own, and
/// `token` is null or live and not below it.
pub(crate) unsafe fn rebind_reader(
    state: *mut HewCoroState,
    token: *mut HewCancellationToken,
    cleanup_level: u32,
) {
    // SAFETY: the caller owns the whole chain of the body's lexical scopes.
    unsafe {
        let mut context = (*state).invocation.context.cast::<InvocationContext>();
        while let Some(enclosing) = context.as_mut() {
            enclosing.cleanup_level = cleanup_level;
            if enclosing.previous.is_null() {
                crate::cancel_token::hew_cancel_token_move(enclosing.token, token);
            }
            context = enclosing.previous;
        }
    }
}

/// The context of an invocation that owns it, below which its scopes nest.
/// # Safety
/// `state` owns its context, whose lexical scopes stay as they are for the
/// returned borrow.
unsafe fn base_context<'a>(state: *const HewCoroState) -> &'a InvocationContext {
    // SAFETY: the caller keeps the whole chain live.
    unsafe {
        let mut base = (*state).execution();
        while let Some(enclosing) = base.previous.as_ref() {
            base = enclosing;
        }
        base
    }
}

/// End the read of a producer that suspended for its next reader. What its
/// scopes still run follows nobody meanwhile: the last reader's cancellation
/// and deadline are over with its read.
/// # Safety
/// The caller exclusively owns the suspended producer.
pub(crate) unsafe fn leave_reader(state: *mut HewCoroState) {
    // SAFETY: the caller owns the whole chain of the body's lexical scopes.
    unsafe {
        let base = base_context(state);
        if base
            .token
            .as_ref()
            .is_some_and(HewCancellationToken::has_children)
        {
            crate::cancel_token::hew_cancel_token_move(base.token, std::ptr::null_mut());
        }
    }
}

/// Bind a suspended invocation to a consumer outside every actor turn.
/// # Safety
/// The caller exclusively owns the suspended invocation.
pub(crate) unsafe fn unbind_consumer(state: *mut HewCoroState) {
    // SAFETY: the caller owns this invocation exclusively.
    let execution = unsafe { (*state).execution_mut() };
    execution.actor_turn = crate::lifetime::live_actors::ActorIncarnation::NONE;
    execution.actor_message_type = crate::execution_context::NO_MESSAGE;
    execution.set_construction(None);
}

/// One deferred region of resumable code in an invocation's poll suppression.
/// The low half counts everything that suppresses polls. The high half counts
/// only such regions, each of which the running thread counts too.
const DEFERRED_REGION: u32 = (1 << 16) | 1;

/// Count the deferred regions that `state` and its callers are inside in or
/// out of the running thread's count.
/// # Safety
/// `state` is the live invocation this thread runs.
unsafe fn count_open_regions(state: *const HewCoroState, entering: bool) {
    // SAFETY: the caller runs this live invocation.
    let open = unsafe { (*state).invocation.poll_suppression } >> 16;
    let open = open.cast_signed();
    crate::turn_poll::suppress(if entering { open } else { -open });
}

/// Replace the poll suppression `lent` to a suspended producer by its last
/// consumer with that of `consumer`, beside what its own regions hold.
/// # Safety
/// The caller exclusively owns the suspended producer.
pub(crate) unsafe fn lend_suppression(
    state: *mut HewCoroState,
    consumer: Option<&HewCoroState>,
    lent: &mut u32,
) {
    let next = consumer.map_or(0, |consumer| consumer.invocation.poll_suppression & 0xFFFF);
    // SAFETY: the caller owns the producer exclusively.
    let own = unsafe { &mut (*state).invocation.poll_suppression };
    *own = *own - *lent + next;
    *lent = next;
}

/// Retained cancellation token and wake target for an invocation that may be
/// cancelled by an owner other than the suspended invocation itself.
/// It never points into a coroutine frame or invocation state.
#[derive(Debug)]
pub(crate) struct RetainedCancellation {
    token: *mut HewCancellationToken,
    waker: OwnedWaker,
}

// SAFETY: the retained token and readiness descriptor support concurrent requests.
unsafe impl Send for RetainedCancellation {}
// SAFETY: as above.
unsafe impl Sync for RetainedCancellation {}

impl RetainedCancellation {
    pub(crate) fn new(state: &HewCoroState) -> Self {
        let execution = state.execution();
        // SAFETY: the live invocation retains this token through the increment.
        unsafe { hew_cancel_token_retain(execution.token) };
        Self {
            token: execution.token,
            waker: execution.waker.clone(),
        }
    }

    pub(crate) fn cancel(&self, reason: i32) {
        // SAFETY: this registration retains the independent construction token.
        unsafe { hew_cancel_token_cancel(self.token, reason) };
        self.waker.wake();
    }

    pub(crate) fn is_requested(&self) -> bool {
        // SAFETY: this registration retains the token.
        unsafe { hew_cancel_token_is_requested(self.token) != 0 }
    }
}

impl Drop for RetainedCancellation {
    fn drop(&mut self) {
        // SAFETY: this registration owns one retained reference.
        unsafe { hew_cancel_token_release(self.token) };
    }
}

/// Cancellation association for one actor stream producer. The channel owns
/// this registration while open; the invocation also retains it until finish.
#[derive(Debug)]
pub(crate) struct ActorStreamCancellation {
    retained: RetainedCancellation,
    reader_closed: std::sync::atomic::AtomicBool,
}

// SAFETY: cancellation only touches atomics, the retained token, and waker.
unsafe impl Send for ActorStreamCancellation {}
// SAFETY: cancellation may be requested concurrently with invocation finish.
unsafe impl Sync for ActorStreamCancellation {}

impl ActorStreamCancellation {
    pub(crate) fn new(state: &HewCoroState) -> Self {
        Self {
            retained: RetainedCancellation::new(state),
            reader_closed: std::sync::atomic::AtomicBool::new(false),
        }
    }

    pub(crate) fn acknowledge(&self) {
        self.retained.waker.wake();
    }

    pub(crate) fn close_reader(&self) {
        self.reader_closed.store(true, Ordering::Release);
        self.retained.cancel(ACTOR_STREAM_READER_CLOSED_REASON);
    }

    pub(crate) fn reader_closed(&self) -> bool {
        self.reader_closed.load(Ordering::Acquire)
    }

    pub(crate) fn caused_cancellation(&self, state: &HewCoroState) -> bool {
        self.reader_closed()
            // SAFETY: `state` is live through actor completion; its token owns
            // the parent chain consulted by the reason lookup.
            && unsafe { cancel_token_reason(state.execution().token) }
                == ACTOR_STREAM_READER_CLOSED_REASON
    }
}

/// Invocation-owned half of a channel's producer-cancellation registration.
/// It keeps the core alive through completion and removes only this binding.
#[derive(Debug)]
pub(crate) struct ActorStreamBinding {
    pub(crate) core: std::sync::Arc<crate::channel_core::ChannelCore>,
    pub(crate) cancellation: std::sync::Arc<ActorStreamCancellation>,
}

#[repr(u8)]
enum CleanupFault {
    None,
    Local,
    Inherited,
}

#[repr(u8)]
enum CleanupIo {
    Normal,
    Abandon,
    InheritedAbandon,
}

impl Drop for InvocationContext {
    fn drop(&mut self) {
        if let Some(rare) = self.rare.as_mut() {
            if let Some(stage) = rare.spawning_stage.take() {
                crate::actor_caller::restore_stage(stage);
            }
            if let Some(binding) = rare.actor_stream.take() {
                binding.core.unbind_actor_stream(&binding.cancellation);
            }
        }
        // SAFETY: this context owns its subscription and retained token.
        unsafe {
            hew_cancel_unobserve(self.observer);
            hew_cancel_token_release(self.token);
        }
        if let Some(budget) = self.budget.take() {
            crate::recycle::release_arc(&BUDGETS, budget);
        }
    }
}

impl HewCoroState {
    pub(crate) fn bind_actor_stream(
        &mut self,
        core: std::sync::Arc<crate::channel_core::ChannelCore>,
    ) -> bool {
        if self.execution().actor_stream().is_some() {
            return false;
        }
        let cancellation = std::sync::Arc::new(ActorStreamCancellation::new(self));
        if !core.bind_actor_stream(std::sync::Arc::clone(&cancellation)) {
            return false;
        }
        self.execution_mut()
            .rare
            .get_or_insert_with(Box::default)
            .actor_stream = Some(ActorStreamBinding { core, cancellation });
        true
    }

    fn with_context(context: *mut InvocationContext, flags: u8, poll_suppression: u32) -> Self {
        Self {
            invocation: hew_cabi::coro::HewCoroInvocation {
                context: context.cast(),
                status: AtomicI32::new(CoroStatus::Pending as i32),
                private_status: AtomicI32::new(1),
                poll_suppression,
                lexical_depth: 0,
                flags,
                cleanup_fault: std::sync::atomic::AtomicU8::new(CleanupFault::None as u8),
                cleanup_abandon_io: std::sync::atomic::AtomicU8::new(CleanupIo::Normal as u8),
                managed_frame: std::ptr::null(),
            },
        }
    }

    pub(crate) fn execution(&self) -> &InvocationContext {
        // SAFETY: an initialized invocation owns its context or borrows it from
        // its suspended caller, which outlives this invocation.
        unsafe { &*self.invocation.context.cast::<InvocationContext>() }
    }

    pub(crate) fn execution_mut(&mut self) -> &mut InvocationContext {
        assert!(
            self.invocation.flags & hew_cabi::coro::OWNS_CONTEXT != 0
                || self.invocation.lexical_depth != 0
        );
        // SAFETY: this invocation owns the context and exclusively executes.
        unsafe { &mut *self.invocation.context.cast::<InvocationContext>() }
    }

    fn leave_context(&mut self) {
        assert_ne!(self.invocation.lexical_depth, 0);
        // SAFETY: every entered lexical context is exclusively owned by this
        // record; all child operations have finished before its scope leaves.
        let context = unsafe { Box::from_raw(self.invocation.context.cast::<InvocationContext>()) };
        self.invocation.context = context.previous.cast();
        self.invocation.lexical_depth -= 1;
        drop(context);
    }
}

impl Drop for HewCoroState {
    fn drop(&mut self) {
        debug_assert_eq!(
            self.invocation.flags & hew_cabi::coro::HEAP_ALLOCATED,
            0,
            "heap-allocated HewCoroState must be freed via hew_coro_state_free"
        );
        while self.invocation.lexical_depth != 0 {
            self.leave_context();
        }
        if self.invocation.flags & hew_cabi::coro::OWNS_CONTEXT != 0 {
            // SAFETY: this non-heap record owns a separately boxed base context
            // and every nested frame has been destroyed before the invocation
            // is released.
            drop(unsafe { Box::from_raw(self.invocation.context.cast::<InvocationContext>()) });
        }
    }
}

thread_local! {
    /// Retired invocation-state blocks: every heap state of a warmed ask
    /// reuses one instead of allocating.
    static OWNED_STATES: crate::recycle::BoxCache<OwnedCoroState> =
        const { crate::recycle::BoxCache::new() };
    /// Retired shared safepoint countdowns.
    static BUDGETS: crate::recycle::ArcCache<AtomicU32> =
        const { crate::recycle::ArcCache::new() };
}

/// Allocate a fused `HewCoroState` + base `InvocationContext` in one heap block.
fn allocate_owned(context: InvocationContext, poll_suppression: u32) -> *mut HewCoroState {
    let owned = crate::recycle::boxed(
        &OWNED_STATES,
        OwnedCoroState {
            state: HewCoroState::with_context(
                std::ptr::null_mut(),
                hew_cabi::coro::OWNS_CONTEXT | hew_cabi::coro::HEAP_ALLOCATED,
                poll_suppression,
            ),
            context,
        },
    );
    // SAFETY: `owned` is uniquely owned and `state` sits at offset 0. Derive
    // `context` directly from `owned` and return `owned.cast()` (not
    // `&raw mut (*owned).state`) so the returned pointer keeps provenance over
    // the entire `OwnedCoroState` allocation for `hew_coro_state_free`.
    unsafe {
        (*owned).state.invocation.context = (&raw mut (*owned).context).cast();
        owned.cast::<HewCoroState>()
    }
}

/// Build a context from a transferred token reference and a retained wake target.
unsafe fn context_with_token(
    waker: *const HewWaker,
    token: *mut HewCancellationToken,
    budget: OnceLock<Arc<AtomicU32>>,
    previous: *mut InvocationContext,
) -> InvocationContext {
    // SAFETY: the caller keeps the descriptor and transferred token live.
    let waker = unsafe { OwnedWaker::retain(&*waker) };
    let observer = if token.is_null() {
        std::ptr::null_mut()
    } else {
        // SAFETY: the retained descriptor and token stay live in this context.
        unsafe { hew_cancel_observe(token, waker.descriptor()) }
    };
    InvocationContext {
        actor_turn: crate::lifetime::live_actors::ActorIncarnation::NONE,
        rc_owner: crate::rc::current_allocations(),
        value_owner: crate::owned_value_budget::current_owner(),
        actor_message_type: crate::execution_context::NO_MESSAGE,
        incoming: crate::call_metadata::DeliveryContext::default(),
        trace: crate::tracing::HewTraceContext::default(),
        actor_caller: crate::actor_caller::HewCallerStamp::default(),
        request_deadline: crate::request_deadline::RequestDeadline::current(),
        io_deadline: std::cell::Cell::default(),
        budget,
        waker,
        token,
        observer,
        previous,
        rare: None,
        resumed_by_operation: false,
        cleanup_level: 0,
        yielded_in_cleanup: std::cell::Cell::new(false),
        release_queue: std::ptr::null_mut(),
    }
}

unsafe fn new_state(
    waker: *const HewWaker,
    parent_token: *mut HewCancellationToken,
    budget: OnceLock<Arc<AtomicU32>>,
    poll_suppression: u32,
) -> *mut HewCoroState {
    if waker.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller keeps the optional parent token live during creation.
    let token = unsafe { hew_cancel_token_new_child(parent_token) };
    // SAFETY: the new context owns token and retains the caller's wake target.
    let context = unsafe { context_with_token(waker, token, budget, std::ptr::null_mut()) };
    allocate_owned(context, poll_suppression)
}

/// Create an independently owned execution boundary.
///
/// # Safety
/// `waker` points to a live descriptor obeying `HewWaker`'s contract. `token` is
/// null or a live parent token. Destroy the LLVM frame before freeing the state.
pub unsafe extern "C" fn hew_coro_state_new(
    waker: *const HewWaker,
    token: *mut HewCancellationToken,
) -> *mut HewCoroState {
    // SAFETY: the caller keeps both inputs live during construction.
    unsafe { new_state(waker, token, OnceLock::new(), 0) }
}

/// Create an execution boundary that retains an already-dedicated cancellation
/// token (such as a `HewTask`'s private child token) instead of allocating a
/// redundant nested token.
///
/// # Safety
/// `waker` points to a live descriptor obeying `HewWaker`'s contract. `token` is
/// a live token dedicated to this execution (or null). Destroy the LLVM frame
/// before freeing the state.
pub(crate) unsafe fn new_sharing_token(
    waker: *const HewWaker,
    token: *mut HewCancellationToken,
) -> *mut HewCoroState {
    if waker.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller keeps both inputs live during construction.
    unsafe {
        hew_cancel_token_retain(token);
        let context = context_with_token(waker, token, OnceLock::new(), std::ptr::null_mut());
        allocate_owned(context, 0)
    }
}

/// The chain that `cleanup` shared its budget with goes on. Polls in a cleanup
/// don't end its turn, and may all fall into it where closes do most of the
/// work, so a turn asked to end polls again at its next step.
fn leave_cleanup(cleanup: &InvocationContext) {
    if let (Some(budget), true) = (cleanup.budget.get(), crate::actor_native::turn_is_ending()) {
        budget.store(1, Ordering::Relaxed);
        crate::turn_poll::poll_at_next_step();
    }
}

/// Release an invocation record after its LLVM frame and operation handles.
///
/// # Safety
/// `state` is null or live, allocated by `hew_coro_state_new`/`cleanup_child` or
/// initialized in caller-owned storage by generated code. Release
/// exactly once, without concurrent access; borrowed parent context stays live.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_free(state: *mut HewCoroState) {
    if !state.is_null() {
        // SAFETY: the initialized record remains live until released here.
        let flags = unsafe { (*state).invocation.flags };
        if flags & hew_cabi::coro::HEAP_ALLOCATED != 0 {
            debug_assert_ne!(
                flags & hew_cabi::coro::OWNS_CONTEXT,
                0,
                "heap-allocated HewCoroState always owns its inline base context"
            );
            // SAFETY: every `HEAP_ALLOCATED` state came from `allocate_owned`
            // as an `OwnedCoroState` with `state` at offset 0 and `context`
            // inline. Clear ownership flags before unwinding lexical layers so
            // `HewCoroState::drop` never passes the inline `context` to
            // `Box::from_raw`.
            unsafe {
                let owned = state.cast::<OwnedCoroState>();
                if (*owned).context.cleanup_level > 0 {
                    leave_cleanup(&(*owned).context);
                }
                (*owned).state.invocation.flags &=
                    !(hew_cabi::coro::OWNS_CONTEXT | hew_cabi::coro::HEAP_ALLOCATED);
                while (*owned).state.invocation.lexical_depth != 0 {
                    (*owned).state.leave_context();
                }
                debug_assert_eq!(
                    (*owned).state.invocation.context,
                    (&raw mut (*owned).context).cast()
                );
                (*owned).state.invocation.context = std::ptr::null_mut();
                crate::recycle::free_boxed(&OWNED_STATES, owned);
            }
        } else {
            // SAFETY: this is initialized caller storage, retained past drop.
            unsafe { std::ptr::drop_in_place(state) };
        }
    }
}

/// Initialize an ordinary invocation the way generated code does in the
/// caller's LLVM frame: it borrows the parent's context and suppression.
///
/// # Safety
/// `storage` is writable and aligned for `HewCoroInvocation`, and uninitialized
/// or previously released. `parent` stays live and suspended throughout the
/// child invocation. Destroy the child's LLVM frame, then release its record,
/// before reusing this storage or resuming/releasing its parent.
#[cfg(test)]
pub(crate) unsafe fn hew_coro_state_init_child(
    storage: *mut HewCoroState,
    parent: *const HewCoroState,
) {
    // SAFETY: the caller retains the suspended, initialized parent record.
    let parent = unsafe { &*parent };
    let child = HewCoroState::with_context(
        parent.invocation.context.cast(),
        0,
        parent.invocation.poll_suppression,
    );
    // SAFETY: the caller provides uninitialized, aligned frame storage.
    unsafe { storage.write(child) };
}

/// Initialize a checked actor construction in ordinary caller-owned storage.
/// Its allocation list is transferred unchanged when the actor is published.
///
/// # Safety
/// The storage and parent obey an ordinary child invocation's lifetime contract.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_init_construction(
    storage: *mut HewCoroState,
    parent: *const HewCoroState,
) {
    // SAFETY: the suspended caller retains its execution context and token.
    let parent = unsafe { &*parent };
    let execution = parent.execution();
    let construction = Construction::new(&execution.waker, execution.construction());
    let waker = Construction::waker(&construction);
    // A cancellation of its function does not reach what a deferred region
    // starts.
    let above = if parent.invocation.poll_suppression == 0 {
        execution.token
    } else {
        std::ptr::null_mut()
    };
    // SAFETY: construction can be cancelled independently of its spawning caller.
    let token = unsafe { hew_cancel_token_new_child(above) };
    // SAFETY: the waker stays live through initialization.
    let mut context = unsafe {
        context_with_token(
            waker.descriptor(),
            token,
            OnceLock::from(Arc::clone(execution.shared_budget())),
            std::ptr::null_mut(),
        )
    };
    let spawning_stage = crate::actor_caller::enter_construction();
    if let Some(stage) = spawning_stage {
        context.rare.get_or_insert_with(Box::default).spawning_stage = Some(stage);
    }
    context.set_construction(Some(construction));
    // A member start constructs its member and nothing else. An actor that
    // the member's own `init` spawns is constructed from this context, which
    // holds, and so awaits nobody.
    if let Some(Adoption::Awaited(hold)) = execution.rare.as_ref().and_then(|r| r.adoption.as_ref())
    {
        // Whatever the start published before this construction was for an
        // argument, which this construction's `init` may wait on.
        hold.release();
        context.rare.get_or_insert_with(Box::default).adoption =
            Some(Adoption::Held(std::sync::Arc::clone(hold)));
    }
    context.resumed_by_operation = execution.resumed_by_operation;
    context.cleanup_level = execution.cleanup_level;
    context.actor_message_type = execution.actor_message_type;
    context.set_actor_link_target(execution.actor_link_target());
    context.actor_caller = execution.actor_caller;
    context.incoming.clone_from(&execution.incoming);
    context.trace = execution.trace;
    // Spawning a new actor never lends it the handler's incoming expiry.
    context.request_deadline = crate::request_deadline::RequestDeadline::default();
    context.rc_owner = Some(std::sync::Arc::default());
    context.value_owner.clone_from(&execution.value_owner);
    let child = HewCoroState::with_context(
        Box::into_raw(Box::new(context)),
        hew_cabi::coro::OWNS_CONTEXT,
        parent.invocation.poll_suppression,
    );
    // SAFETY: the caller grants aligned, uninitialized invocation storage.
    unsafe { storage.write(child) };
}

/// Detach the next failed-construction survivor wave, or finish its owner.
/// Successful publication has already transferred the list and returns null.
///
/// # Safety
/// `state` is the exclusively executing construction invocation. Prior waves
/// and scoped children have drained before calling again.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_rc_sweep(
    state: *mut HewCoroState,
) -> *mut crate::release_walker::HewReleaseCursor {
    // SAFETY: the generated construction body owns this execution context.
    let execution = unsafe { &mut *state }.execution_mut();
    let Some(owner) = &execution.rc_owner else {
        return std::ptr::null_mut();
    };
    // SAFETY: ordinary body cleanup and scoped children have quiesced.
    if let Some(cursor) = unsafe { owner.sweep() } {
        cursor
    } else {
        execution.rc_owner = None;
        std::ptr::null_mut()
    }
}

/// Create a cleanup invocation with independent cancellation ancestry.
///
/// # Safety
/// `parent` is live through construction. Destroy the cleanup LLVM frame before
/// freeing its returned state, exactly as for an ordinary invocation.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_cleanup_child(
    parent: *const HewCoroState,
) -> *mut HewCoroState {
    // SAFETY: the caller retains the optional parent during construction.
    let Some(parent) = (unsafe { parent.as_ref() }) else {
        return std::ptr::null_mut();
    };
    // SAFETY: parent retains its descriptor; null starts fresh token ancestry.
    let mut context = unsafe {
        owned_child_context(
            parent,
            std::ptr::null_mut(),
            crate::request_deadline::RequestDeadline::default(),
        )
    };
    context.cleanup_level += 1;
    let child = allocate_owned(context, parent.invocation.poll_suppression);
    // SAFETY: the new state and context are uniquely owned until returned.
    unsafe {
        (*child).invocation.cleanup_fault.store(
            if parent.invocation.cleanup_fault.load(Ordering::Acquire) == CleanupFault::None as u8 {
                CleanupFault::None as u8
            } else {
                CleanupFault::Inherited as u8
            },
            Ordering::Release,
        );
        if cleanup_abandons_io(parent) || cancel_requested(parent) {
            abandon_cleanup_io(child);
        }
    }
    child
}

/// Create a cleanup invocation for the last step of `parent`'s release, which
/// may leave its own last owners where the parent could.
///
/// # Safety
/// As [`hew_coro_state_cleanup_child`].
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_tail_cleanup_child(
    parent: *const HewCoroState,
) -> *mut HewCoroState {
    // SAFETY: forwarded parent contract; the child is unique until returned.
    unsafe {
        let child = hew_coro_state_cleanup_child(parent);
        if let Some(child) = child.as_mut() {
            child.execution_mut().release_queue = (*parent).execution().release_queue;
        }
        child
    }
}

/// [`hew_coro_state_cleanup_child`] of the invocation running on this thread,
/// or a state with no caller where none runs, woken through `waker`.
///
/// # Safety
/// `parent` is null or live through construction, and `waker` obeys the
/// descriptor contract. Free the state after every frame that uses it.
pub(crate) unsafe fn hew_coro_state_detached_cleanup(
    parent: *const HewCoroState,
    waker: *const HewWaker,
) -> *mut HewCoroState {
    // SAFETY: forwarded; the new state is uniquely owned until returned.
    unsafe {
        let child = hew_coro_state_cleanup_child(parent);
        if child.is_null() {
            return hew_coro_state_new(waker, std::ptr::null_mut());
        }
        (*child).execution_mut().waker = OwnedWaker::retain(&*waker);
        child
    }
}

/// A native operation can cancel its callback without cancelling the caller.
/// Its record lives in the operation, which destroys the frame before this state.
/// # Safety
/// The parent is live during construction and its wake target obeys the ABI.
pub(crate) unsafe fn operation_child(parent: &HewCoroState) -> HewCoroState {
    // SAFETY: the parent retains its token and context during construction.
    let context = unsafe {
        owned_child_context(
            parent,
            parent.execution().token,
            parent.execution().request_deadline,
        )
    };
    HewCoroState::with_context(
        Box::into_raw(Box::new(context)),
        hew_cabi::coro::OWNS_CONTEXT,
        parent.invocation.poll_suppression,
    )
}

unsafe fn owned_child_context(
    parent: &HewCoroState,
    parent_token: *mut HewCancellationToken,
    deadline: crate::request_deadline::RequestDeadline,
) -> InvocationContext {
    let execution = parent.execution();
    // SAFETY: parent retains its token and wake target during child creation.
    let token = unsafe { hew_cancel_token_new_child(parent_token) };
    // SAFETY: the new context takes this token and retains the shared wake target.
    let mut context = unsafe {
        context_with_token(
            execution.waker.descriptor(),
            token,
            OnceLock::from(Arc::clone(execution.shared_budget())),
            std::ptr::null_mut(),
        )
    };
    context.actor_turn = execution.actor_turn;
    context.copy_inherited_rare(execution);
    context.resumed_by_operation = execution.resumed_by_operation;
    context.cleanup_level = execution.cleanup_level;
    context.rc_owner.clone_from(&execution.rc_owner);
    context.value_owner.clone_from(&execution.value_owner);
    context.actor_message_type = execution.actor_message_type;
    context.actor_caller = execution.actor_caller;
    context.incoming.clone_from(&execution.incoming);
    context.trace = execution.trace;
    context.request_deadline = deadline;
    context
}

/// Resolve the cancellation token that [`wait_child`] shares for `(parent, uncancelled)`.
///
/// # Safety
/// `parent` is null or live through this call.
#[inline]
pub(crate) unsafe fn wait_child_token(
    parent: *const HewCoroState,
    uncancelled: bool,
) -> *mut HewCancellationToken {
    if uncancelled {
        std::ptr::null_mut()
    } else {
        // SAFETY: caller keeps `parent` live if non-null.
        if let Some(parent) = unsafe { parent.as_ref() } {
            parent.execution().token
        } else {
            let context = crate::execution_context::current_context();
            // SAFETY: an installed context and its token are live for the
            // dispatch that runs this code.
            unsafe { context.as_ref() }.map_or(std::ptr::null_mut(), |context| context.cancel_token)
        }
    }
}

/// State of a wait child's cancellation observer when checking whether its
/// [`crate::turn_poll::WaitSignal`] can be reused.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum CancelObserverState {
    /// No observer is registered (the wait state's token is null).
    None,
    /// One observer is registered and no concurrent sweep holds a clone of it,
    /// so it accounts for exactly one extra strong reference to the wait signal.
    Exclusive,
    /// A concurrent cancellation sweep still holds a clone of the observer.
    Shared,
}

/// Inspect the cancellation observer attached to `state`.
///
/// # Safety
/// `state` is a live invocation from [`wait_child`].
#[inline]
pub(crate) unsafe fn cancel_observer_state(state: *const HewCoroState) -> CancelObserverState {
    // SAFETY: caller retains `state` for this read.
    let observer = unsafe { &*state }.execution().observer;
    if observer.is_null() {
        CancelObserverState::None
    } else {
        // SAFETY: `observer` belongs to this live context until drop.
        if unsafe { cancel_observer_is_exclusive(observer) } {
            CancelObserverState::Exclusive
        } else {
            CancelObserverState::Shared
        }
    }
}

/// Whether `state` is still clean enough to be retained by its turn for the
/// next stackful wait (no open lexical scopes, streams, adoption holds, or
/// spawning stage attached).
///
/// # Safety
/// `state` is a live invocation from [`wait_child`] with no concurrent user.
#[inline]
pub(crate) unsafe fn can_reuse_wait_child(state: *const HewCoroState) -> bool {
    // SAFETY: caller exclusively owns `state`.
    let state = unsafe { &*state };
    state.invocation.lexical_depth == 0
        && state.execution().rare.as_ref().is_none_or(|rare| {
            rare.actor_stream.is_none() && rare.spawning_stage.is_none() && rare.adoption.is_none()
        })
}

/// Populate every inherited field of a stackful wait child's execution context
/// from `parent` (or ambient thread state when `parent` is `None`). Both
/// [`wait_child`] and [`reuse_wait_child`] use this single initializer so new
/// inherited fields are written once.
#[inline]
fn populate_wait_child_context(
    context: &mut InvocationContext,
    parent: Option<&HewCoroState>,
    uncancelled: bool,
) {
    context.resumed_by_operation = true;
    if let Some(parent) = parent {
        let execution = parent.execution();
        context.actor_turn = execution.actor_turn;
        context.actor_message_type = execution.actor_message_type;
        context.actor_caller = execution.actor_caller;
        context.trace = execution.trace;
        context.request_deadline = if uncancelled {
            crate::request_deadline::RequestDeadline::ambient()
        } else {
            execution.request_deadline
        };
        context.io_deadline.set(execution.io_deadline.get());
        context.cleanup_level = execution.cleanup_level + u32::from(uncancelled);
        let same_rc = match (&context.rc_owner, &execution.rc_owner) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        };
        if !same_rc {
            context.rc_owner.clone_from(&execution.rc_owner);
        }
        let same_owner = match (&context.value_owner, &execution.value_owner) {
            (None, None) => true,
            (Some(a), Some(b)) => a.ptr_eq(b),
            _ => false,
        };
        if !same_owner {
            context.value_owner.clone_from(&execution.value_owner);
        }
        if !context.incoming.same_snapshot(&execution.incoming) {
            context.incoming.clone_from(&execution.incoming);
        }
        if execution.rare.is_some() || context.rare.is_some() {
            if let Some(rare) = context.rare.as_deref_mut() {
                rare.construction = None;
                rare.actor_link_target = None;
            }
            context.copy_inherited_rare(execution);
        }
    } else {
        context.actor_turn = crate::lifetime::live_actors::ActorIncarnation::NONE;
        context.actor_message_type = crate::execution_context::NO_MESSAGE;
        context.actor_caller = crate::actor_caller::HewCallerStamp::default();
        context.trace = crate::tracing::HewTraceContext::default();
        context.incoming = crate::call_metadata::DeliveryContext::default();
        context.request_deadline = if uncancelled {
            crate::request_deadline::RequestDeadline::ambient()
        } else {
            crate::request_deadline::RequestDeadline::current()
        };
        context
            .io_deadline
            .set(crate::request_deadline::RequestDeadline::default());
        context.cleanup_level = u32::from(uncancelled);
        let current_rc = crate::rc::current_allocations();
        let same_rc = match (&context.rc_owner, &current_rc) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        };
        if !same_rc {
            context.rc_owner = current_rc;
        }
        let current_owner = crate::owned_value_budget::current_owner();
        let same_owner = match (&context.value_owner, &current_owner) {
            (None, None) => true,
            (Some(a), Some(b)) => a.ptr_eq(b),
            _ => false,
        };
        if !same_owner {
            context.value_owner = current_owner;
        }
        if let Some(rare) = context.rare.as_deref_mut() {
            rare.construction = None;
            rare.actor_link_target = None;
        }
    }
}

/// Refresh a turn-cached heap wait state in place for the next wait sharing the
/// same `(parent, token, uncancelled)` context, avoiding allocation and cancel
/// observer churn.
///
/// # Safety
/// `state` came from [`wait_child`] with matching `(parent, token, uncancelled)`,
/// is exclusively owned by the running turn, and has `lexical_depth == 0`.
pub(crate) unsafe fn reuse_wait_child(
    state: *mut HewCoroState,
    parent: *const HewCoroState,
    uncancelled: bool,
) {
    // SAFETY: caller keeps `parent` live through this call.
    let parent = unsafe { parent.as_ref() };
    // SAFETY: caller exclusively owns `state`.
    let state = unsafe { &mut *state };
    state
        .invocation
        .status
        .store(CoroStatus::Pending as i32, Ordering::Relaxed);
    state.invocation.private_status.store(1, Ordering::Relaxed);
    state.invocation.poll_suppression =
        parent.map_or(0, |parent| parent.invocation.poll_suppression) + u32::from(uncancelled);
    state
        .invocation
        .cleanup_fault
        .store(CleanupFault::None as u8, Ordering::Relaxed);
    state
        .invocation
        .cleanup_abandon_io
        .store(CleanupIo::Normal as u8, Ordering::Relaxed);
    state.invocation.managed_frame = std::ptr::null();
    let context = state.execution_mut();
    context.yielded_in_cleanup.set(false);
    context.release_queue = std::ptr::null_mut();
    populate_wait_child_context(context, parent, uncancelled);
}

/// The state an ordinary function polls one operation with while its turn
/// waits on it: the context of `parent`, the published invocation the code
/// belongs to, but woken through `waker`. Cancellation reaches it through the
/// parent's token, which it shares; with no parent, it shares the running
/// execution context's token, if any. Work that a deferred region does is
/// `uncancelled`: it runs to its end although its function is unwinding. It
/// still sees that function's deadline, as the region itself does, but what it
/// sends does not take it.
///
/// # Safety
/// `parent` is null or live through this call, and `waker` obeys the
/// `HewWaker` contract.
pub(crate) unsafe fn wait_child(
    parent: *const HewCoroState,
    waker: &HewWaker,
    uncancelled: bool,
) -> *mut HewCoroState {
    // SAFETY: the caller keeps a non-null parent live through this call.
    let token = unsafe { wait_child_token(parent, uncancelled) };
    // SAFETY: the caller keeps a non-null parent live through this call.
    let parent = unsafe { parent.as_ref() };
    // SAFETY: the new context owns this reference to a live token or null.
    unsafe { hew_cancel_token_retain(token) };
    let budget = match parent {
        Some(parent) => OnceLock::from(Arc::clone(parent.execution().shared_budget())),
        None => OnceLock::new(),
    };
    // SAFETY: the waker and token stay live through construction.
    let mut context = unsafe { context_with_token(waker, token, budget, std::ptr::null_mut()) };
    populate_wait_child_context(&mut context, parent, uncancelled);
    allocate_owned(
        context,
        parent.map_or(0, |parent| parent.invocation.poll_suppression) + u32::from(uncancelled),
    )
}

/// Retain the fault-disclosure state of one consuming cleanup invocation.
/// The diagnostic remains borrowed; freeing the invocation ends this scope.
/// # Safety
/// Both pointers are null or live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_set_cleanup_fault(
    state: *const HewCoroState,
    fault: *const crate::fault::HewFault,
) {
    // SAFETY: the caller retains the optional invocation and diagnostic.
    if let Some(state) = unsafe { state.as_ref() } {
        // SAFETY: the caller retains this optional diagnostic for this call.
        let failed = unsafe { fault.as_ref() }.is_some_and(|fault| {
            !matches!(
                fault.code(),
                crate::fault::HEW_FAULT_CANCELLED
                    | crate::fault::HEW_FAULT_DEADLINE
                    | crate::fault::HEW_FAULT_RACE_LOST
            )
        });
        // A nested release's empty local fault slot cannot erase the fault
        // whose cleanup created it. The parent owns and eventually clears that
        // fault; this shielded invocation retains its inherited disposition.
        if state.invocation.cleanup_fault.load(Ordering::Acquire) != CleanupFault::Inherited as u8 {
            state.invocation.cleanup_fault.store(
                if failed {
                    CleanupFault::Local as u8
                } else {
                    CleanupFault::None as u8
                },
                Ordering::Release,
            );
        }
        if state.invocation.cleanup_abandon_io.load(Ordering::Acquire)
            != CleanupIo::InheritedAbandon as u8
        {
            state.invocation.cleanup_abandon_io.store(
                if fault.is_null() {
                    CleanupIo::Normal as u8
                } else {
                    CleanupIo::Abandon as u8
                },
                Ordering::Release,
            );
        }
    }
}

pub(crate) unsafe fn cleanup_fault_owner(state: *const HewCoroState) -> Option<u64> {
    // SAFETY: this optional state is retained by the consuming callback.
    let state = unsafe { state.as_ref() }?;
    let id = state.execution().actor_turn.actor_id();
    (id != 0 && state.invocation.cleanup_fault.load(Ordering::Acquire) != CleanupFault::None as u8)
        .then_some(id)
}

/// # Safety
/// The optional cleanup invocation stays live while its disposition is set.
pub(crate) unsafe fn abandon_cleanup_io(state: *const HewCoroState) {
    // SAFETY: the caller retains the cleanup state for this invocation.
    if let Some(state) = unsafe { state.as_ref() } {
        state
            .invocation
            .cleanup_abandon_io
            .store(CleanupIo::InheritedAbandon as u8, Ordering::Release);
    }
}

/// # Safety
/// The optional cleanup invocation stays live during inspection.
pub(crate) unsafe fn cleanup_abandons_io(state: *const HewCoroState) -> bool {
    // SAFETY: the caller retains this optional invocation.
    unsafe { state.as_ref() }.is_some_and(|state| {
        state.invocation.cleanup_abandon_io.load(Ordering::Acquire) != CleanupIo::Normal as u8
    })
}

/// Request cancellation of an independently owned execution boundary.
/// Ordinary nested calls inherit their parent's cancellation authority.
///
/// # Safety
/// `state` is live and was created by `hew_coro_state_new` or
/// `hew_coro_state_cleanup_child`, never an ordinary child invocation.
/// The caller excludes concurrent execution and teardown, keeping its current
/// lexical context stable. External cancellers use the retained token instead.
pub unsafe extern "C" fn hew_coro_state_cancel(state: *const HewCoroState) {
    if !state.is_null() {
        // SAFETY: the caller keeps the state live through this call.
        if unsafe { (*state).invocation.flags } & hew_cabi::coro::OWNS_CONTEXT == 0 {
            std::process::abort();
        }
        // A scope inside may handle its own cancellation, so the request goes
        // to the token above every scope the frame is in.
        // SAFETY: the caller keeps the state and its owned tokens live.
        unsafe { hew_cancel_token_cancel(base_context(state).token, 1) };
    }
}

/// Borrow the invocation's token when creating a nested structured scope.
///
/// # Safety
/// `state` must remain live for the returned borrow. The scope must retain the
/// token or create its child before returning control to the caller.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_token(
    state: *const HewCoroState,
) -> *mut HewCancellationToken {
    if state.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller keeps the state live for this borrow.
    unsafe { (*state).execution().token }
}

/// The deadline of a request the running body sends: the incoming request's
/// or an enclosing scope's, the earlier one. Expiry constrains outgoing calls
/// without cancelling the receiving actor. What a deferred region sends has
/// none: the region runs to its end after its function's deadline.
///
/// # Safety
/// `state` remains live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_request_deadline(state: *const HewCoroState) -> i64 {
    // SAFETY: forwarded live state.
    unsafe {
        if suppressed(state) {
            crate::request_deadline::RequestDeadline::default().raw()
        } else {
            body_deadline(&*state).raw()
        }
    }
}

/// The deadline that the running body sees, in a deferred region too.
pub(crate) fn body_deadline(state: &HewCoroState) -> crate::request_deadline::RequestDeadline {
    let execution = state.execution();
    // SAFETY: the invocation retains the active lexical token and its ancestry.
    let lexical = unsafe { crate::cancel_token::token_deadline(execution.token) };
    execution.request_deadline.earlier(lexical)
}

/// Enter a lexical cancellation boundary for this invocation's operations.
///
/// # Safety
/// State is exclusively borrowed by its executing frame. Token is a live
/// descendant of the current token. Every entry is paired with a leave after
/// the scope's children and operation producers have drained.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_enter_token(
    state: *mut HewCoroState,
    token: *mut HewCancellationToken,
) {
    // SAFETY: the executing frame exclusively owns its invocation record.
    let state = unsafe { &mut *state };
    let previous = state.invocation.context.cast::<InvocationContext>();
    let execution = state.execution();
    // SAFETY: the scope supplies a live token, retained by this new context.
    unsafe { hew_cancel_token_retain(token) };
    // SAFETY: the previous context stays live until this scope has left.
    let mut context = unsafe {
        context_with_token(
            execution.waker.descriptor(),
            token,
            OnceLock::from(Arc::clone(execution.shared_budget())),
            previous,
        )
    };
    context.actor_turn = execution.actor_turn;
    context.copy_inherited_rare(execution);
    context.resumed_by_operation = execution.resumed_by_operation;
    context.cleanup_level = execution.cleanup_level;
    context.rc_owner.clone_from(&execution.rc_owner);
    context.value_owner.clone_from(&execution.value_owner);
    context.actor_message_type = execution.actor_message_type;
    context.actor_caller = execution.actor_caller;
    context.incoming.clone_from(&execution.incoming);
    context.trace = execution.trace;
    context.request_deadline = execution.request_deadline;
    context.io_deadline.set(execution.io_deadline.get());
    state.invocation.context = Box::into_raw(Box::new(context)).cast();
    state.invocation.lexical_depth += 1;
}

/// Restore the enclosing execution context after lexical cleanup.
///
/// # Safety
/// State is exclusively executing with a matching token entry. Its scope's
/// children and operations have drained before this boundary is released.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_leave_token(state: *mut HewCoroState) {
    // SAFETY: the executing frame owns the record and its lexical context.
    unsafe { &mut *state }.leave_context();
}

/// Borrow the readiness descriptor for registration of an operation.
///
/// # Safety
/// `state` must be live. The returned pointer is borrowed until state teardown;
/// an operation must retain the descriptor before returning to its caller.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_waker(state: *const HewCoroState) -> *const HewWaker {
    if state.is_null() {
        return std::ptr::null();
    }
    // SAFETY: caller keeps state live for the borrow.
    unsafe { &*state }.execution().waker.descriptor()
}

/// Let other work run before `state` goes on, as at a safepoint: its next wait
/// ends at once. [`hew_coro_state_go_on`] follows that wait.
///
/// A deferred region may give way while it reads a generator. The thread then
/// runs other code, so it stops counting the region.
///
/// # Safety
/// `state` is the live invocation this thread runs.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_give_way(state: *const HewCoroState) {
    // SAFETY: the caller runs this live invocation.
    unsafe {
        crate::actor_native::note_yield(state);
        count_open_regions(state, false);
        (*state).execution().waker.wake();
    }
}

/// Go on after [`hew_coro_state_give_way`], perhaps on another thread.
///
/// # Safety
/// `state` is the live invocation this thread runs.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_go_on(state: *const HewCoroState) {
    // SAFETY: the caller runs this live invocation.
    unsafe { count_open_regions(state, true) };
}

/// Whether the running body is cancelled. A deferred region runs to
/// completion, so nothing it does is.
///
/// # Safety
/// `state` must be a live invocation state.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_is_cancelled(state: *const HewCoroState) -> i32 {
    // SAFETY: forwarded live state.
    i32::from(unsafe { (state.is_null() || !suppressed(state)) && cancel_requested(state) })
}

/// Whether a cancellation was requested on the invocation's current scope,
/// also while a deferred region keeps it from the running body.
///
/// # Safety
/// `state` is null or a live invocation state.
pub(crate) unsafe fn cancel_requested(state: *const HewCoroState) -> bool {
    if state.is_null() {
        return true;
    }
    // SAFETY: the owned or borrowed context keeps its token ancestry live, and
    // retains a non-null token.
    unsafe {
        let token = (*state).execution().token;
        !token.is_null() && hew_cancel_token_is_requested(token) != 0
    }
}

/// Classify cancellation at the current lexical boundary for fault transport.
///
/// # Safety
/// `state` is a live invocation state. Call after observing cancellation, or
/// while cooperatively destroying its frame.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_cancel_code(state: *const HewCoroState) -> i32 {
    // SAFETY: the live state's retained token owns its complete ancestry.
    let reason = unsafe { cancel_token_reason((*state).execution().token) };
    // The actor's existing latch is the authority for an external construction fault.
    // SAFETY: the caller retains this live invocation throughout the query.
    let target = unsafe { &*state }.execution().actor_turn;
    let external = crate::lifetime::live_actors::with_live_incarnation(target, |actor| {
        // SAFETY: the send guard pins this incarnation.
        actor.actor().external_trap.code()
    })
    .flatten();
    if let Some(external) = external {
        return external;
    }
    cancellation_code(reason)
}

/// Stackful calls can observe the same lexical token without a coroutine frame.
pub(crate) fn cancellation_code(reason: i32) -> i32 {
    match reason {
        crate::fault::HEW_FAULT_DEADLINE | crate::fault::HEW_FAULT_RACE_LOST => reason,
        _ => crate::fault::HEW_FAULT_CANCELLED,
    }
}

/// Read the outcome after a ramp/resume returns to its execution owner.
///
/// # Safety
/// `state` must be a live invocation state. Terminal status publishes the
/// caller-owned result/fault slots, which must remain live for this invocation.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_status(state: *const HewCoroState) -> i32 {
    if state.is_null() {
        return -1;
    }
    // SAFETY: state is live; Acquire observes preceding result writes.
    unsafe { &*state }.invocation.status.load(Ordering::Acquire)
}

/// Publish a checked function's existing private status after writing its
/// result or owned fault output. Returns 0 on repeated completion.
///
/// # Safety
/// The caller must exclusively own execution of a live `state`, and have
/// initialized its result (zero status) or owned fault (non-zero status).
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_finish(
    state: *mut HewCoroState,
    private_status: i32,
) -> i32 {
    if state.is_null() {
        return 0;
    }
    // SAFETY: the caller owns execution and keeps state live.
    let state_ref = unsafe { &*state };
    if state_ref.invocation.status.load(Ordering::Acquire) != CoroStatus::Pending as i32 {
        return 0;
    }
    state_ref
        .invocation
        .private_status
        .store(private_status, Ordering::Relaxed);
    // SAFETY: output initialization and exclusive execution are caller duties.
    unsafe {
        hew_coro_state_publish(
            state,
            CoroStatus::from_private_status(private_status) as i32,
        )
    }
}

/// Recover the checked private status after observing terminal completion.
///
/// # Safety
/// `state` must be live and its ramp/resume must have returned terminally.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_private_status(state: *const HewCoroState) -> i32 {
    if state.is_null() {
        return 1;
    }
    // SAFETY: caller retains state and observes it only after execution returns.
    let state = unsafe { &*state };
    match state.invocation.status.load(Ordering::Acquire) {
        status if status == CoroStatus::Complete as i32 => 0,
        status if status == CoroStatus::Fault as i32 || status == CoroStatus::Cancelled as i32 => {
            state.invocation.private_status.load(Ordering::Relaxed)
        }
        _ => 1,
    }
}

/// Publish a yielded value or a terminal result after initializing its output.
/// Returns 0 for an invalid status or a second terminal publication. A generator
/// must reset Yielded to Pending before executing another resume.
///
/// # Safety
/// `state` must be live and the caller must own execution of its frame. The
/// corresponding output must be initialized before publication and cannot be
/// accessed concurrently before the owner's ramp/resume has returned.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_publish(state: *mut HewCoroState, status: i32) -> i32 {
    if state.is_null() || !(1..=4).contains(&status) {
        return 0;
    }
    // SAFETY: caller owns execution; CAS rejects repeated publication.
    i32::from(
        unsafe { &*state }
            .invocation
            .status
            .compare_exchange(
                CoroStatus::Pending as i32,
                status,
                Ordering::Release,
                Ordering::Relaxed,
            )
            .is_ok(),
    )
}

/// Reset a consumed generator yield before resuming its frame.
///
/// # Safety
/// `state` must be live, with exclusive execution ownership. Its yielded value
/// must have been taken or destroyed before this call.
pub unsafe extern "C" fn hew_coro_state_resume_yield(state: *mut HewCoroState) -> i32 {
    if state.is_null() {
        return 0;
    }
    // SAFETY: caller owns the yield and the next resume.
    i32::from(
        unsafe { &*state }
            .invocation
            .status
            .compare_exchange(
                CoroStatus::Yielded as i32,
                CoroStatus::Pending as i32,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok(),
    )
}

/// Borrow the invocation chain's countdown for generated safepoints.
/// A deferred invocation returns null and runs through without polling.
///
/// # Safety
/// The state and its retained budget outlive every use of the returned pointer.
/// Only the currently executing invocation in this serial call chain may read
/// or write the countdown, including after migration to another worker.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_safepoint_budget(
    state: *mut HewCoroState,
    budget: u32,
) -> *mut u32 {
    // SAFETY: the invocation owner retains state throughout execution.
    let state = unsafe { &*state };
    if state.invocation.poll_suppression != 0 {
        return std::ptr::null_mut();
    }
    let countdown = state.execution().shared_budget();
    if countdown.load(Ordering::Relaxed) == 0 {
        countdown.store(budget, Ordering::Relaxed);
    }
    countdown.as_ptr()
}

/// Poll an exhausted compiler-authored countdown. Returns continue, yield or cancel.
/// The execution chain shares its budget, including recursive calls.
///
/// # Safety
/// `state` is live and exclusively executing on the current worker.
/// `budget` is the positive scheduling budget supplied by the compiler.
#[cold]
#[no_mangle]
pub unsafe extern "C" fn hew_coro_safepoint(state: *mut HewCoroState, budget: u32) -> i32 {
    // SAFETY: the invocation owner keeps the state live during execution.
    let state = unsafe { &*state };
    if state.invocation.poll_suppression != 0 {
        return 0;
    }
    state
        .execution()
        .shared_budget()
        .store(budget, Ordering::Relaxed);
    // A publication filter has its worker to itself: it ends at its budget and
    // has nothing to yield to.
    #[cfg(not(target_arch = "wasm32"))]
    if crate::hew_node::admission::evaluating() {
        if crate::hew_node::admission::expired() {
            // The filter's caller refuses the overrun, whichever invocation of
            // the filter meets it first.
            // SAFETY: the state retains its live token.
            unsafe {
                hew_cancel_token_cancel(state.execution().token, crate::fault::HEW_FAULT_DEADLINE);
            }
            return 2;
        }
        return 0;
    }
    crate::driver::safepoint_tick();
    crate::program_end::reach_safepoint();
    // SAFETY: the caller runs this live invocation.
    unsafe { crate::actor_native::poll_turn_stop(state) };
    // SAFETY: state retains the current lexical cancellation ancestry.
    if unsafe { hew_coro_state_is_cancelled(state) } != 0 {
        if crate::coro_root::current_context_is_process_root() {
            crate::program_end::main_yielded();
        }
        return 2;
    }
    // An arm of a selection gives way each time, for its timer or another arm
    // may have won. The WASI driver counts a due timer as work itself.
    let runnable = crate::platform::executor::has_runnable_work()
        || cfg!(not(target_arch = "wasm32")) && crate::turn_poll::stepping_arm();
    if runnable {
        // SAFETY: as above.
        unsafe { crate::actor_native::note_yield(state) };
        state.execution().waker.wake();
        return 1;
    }
    0
}

/// Enter a non-suspending deferred region; child invocations inherit suppression.
///
/// # Safety
/// `state` is live and exclusively executing; every enter has one matching leave.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_safepoint_suppress(state: *mut HewCoroState) {
    // SAFETY: the caller exclusively owns execution of the state.
    unsafe {
        (*state).invocation.poll_suppression += DEFERRED_REGION;
    }
    // The thread's count tells a shutdown deadline that the action runs.
    crate::turn_poll::suppress(1);
}

/// Leave a non-suspending deferred region.
///
/// # Safety
/// `state` is live, exclusively executing, and has an unmatched suppression enter.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_safepoint_restore(state: *mut HewCoroState) {
    // SAFETY: the caller pairs this with the region's enter on every exit.
    unsafe {
        (*state).invocation.poll_suppression -= DEFERRED_REGION;
    }
    crate::turn_poll::suppress(-1);
}

/// Whether polls in this invocation's deferred regions are suppressed.
///
/// # Safety
/// `state` is a live invocation.
pub(crate) unsafe fn suppressed(state: *const HewCoroState) -> bool {
    // SAFETY: the caller keeps the invocation live.
    unsafe { (*state).invocation.poll_suppression != 0 }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::wake::blocking::Readiness;

    #[test]
    fn lexical_cancellation_reaches_nested_calls_then_restores_parent() {
        let (ready, waker) = Readiness::new();
        // SAFETY: locally owned invocation and lexical tokens have balanced
        // references; nested calls stop before their enclosing scope is left.
        unsafe {
            let root = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            let mut state_storage = std::mem::MaybeUninit::uninit();
            let state = state_storage.as_mut_ptr();
            hew_coro_state_init_child(state, root);
            let parent = hew_coro_state_token(state);
            let lexical = hew_cancel_token_new_child(parent);
            hew_coro_state_enter_token(state, lexical);
            let mut child_storage = std::mem::MaybeUninit::uninit();
            let child = child_storage.as_mut_ptr();
            hew_coro_state_init_child(child, state);
            hew_cancel_token_cancel(lexical, crate::fault::HEW_FAULT_DEADLINE);
            hew_cancel_token_cancel(lexical, 1);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_state_is_cancelled(state), 1);
            assert_eq!(hew_coro_state_is_cancelled(child), 1);
            assert_eq!(
                hew_coro_state_cancel_code(child),
                crate::fault::HEW_FAULT_DEADLINE
            );
            assert_eq!(hew_cancel_token_is_requested(parent), 0);
            hew_coro_state_free(child);
            hew_coro_state_leave_token(state);
            hew_cancel_token_release(lexical);
            assert_eq!(hew_coro_state_is_cancelled(state), 0);
            hew_cancel_token_cancel(parent, 1);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_state_is_cancelled(state), 1);
            assert_eq!(
                hew_coro_state_cancel_code(state),
                crate::fault::HEW_FAULT_CANCELLED
            );
            hew_coro_state_free(state);
            hew_coro_state_free(root);
        }
    }

    #[test]
    fn expired_lexical_deadline_is_observed_before_its_timer_wake() {
        let (_, waker) = Readiness::new();
        // SAFETY: the test owns every state and token and releases children first.
        unsafe {
            let parent = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            (*parent).execution_mut().request_deadline =
                crate::request_deadline::RequestDeadline::from_raw(0);
            assert_eq!(hew_coro_state_is_cancelled(parent), 0);
            let lexical = hew_cancel_token_new_child(hew_coro_state_token(parent));
            (*lexical).set_deadline(crate::request_deadline::RequestDeadline::from_raw(0));
            hew_coro_state_enter_token(parent, lexical);
            let mut child_storage = std::mem::MaybeUninit::uninit();
            let child = child_storage.as_mut_ptr();
            hew_coro_state_init_child(child, parent);
            assert_eq!(hew_coro_state_is_cancelled(child), 1);
            assert_eq!(
                hew_coro_state_cancel_code(child),
                crate::fault::HEW_FAULT_DEADLINE
            );
            // A deferred region runs on, and what it sends takes no deadline.
            hew_coro_safepoint_suppress(child);
            assert_eq!(hew_coro_state_is_cancelled(child), 0);
            assert!(cancel_requested(child));
            let unbounded = crate::request_deadline::RequestDeadline::default().raw();
            assert_eq!(hew_coro_state_request_deadline(child), unbounded);
            assert_eq!(body_deadline(&*child).raw(), 0);
            hew_coro_safepoint_restore(child);
            assert_eq!(hew_coro_state_is_cancelled(child), 1);
            assert_eq!(hew_coro_state_request_deadline(child), 0);
            hew_cancel_token_cancel(lexical, crate::fault::HEW_FAULT_CANCELLED);
            assert_eq!(
                hew_coro_state_cancel_code(child),
                crate::fault::HEW_FAULT_DEADLINE
            );
            hew_coro_state_free(child);
            hew_coro_state_leave_token(parent);
            hew_cancel_token_release(lexical);
            assert_eq!(hew_coro_state_is_cancelled(parent), 0);
            hew_coro_state_free(parent);
        }
    }

    #[test]
    fn cancelled_invocation_keeps_token_alive_and_late_wake_survives_teardown() {
        let (ready, waker) = Readiness::new();
        // SAFETY: all invocation handles are locally owned; the operation
        // retains the independent wake descriptor before state teardown.
        unsafe {
            let token = hew_cancel_token_new_child(std::ptr::null_mut());
            let state = hew_coro_state_new(waker.descriptor(), token);
            let operation = OwnedWaker::retain(&*hew_coro_state_waker(state));
            hew_cancel_token_cancel(token, 1);
            hew_cancel_token_release(token);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_state_is_cancelled(state), 1);
            assert_eq!(
                hew_coro_state_publish(state, CoroStatus::Cancelled as i32),
                1
            );
            hew_coro_state_free(state);
            operation.wake();
            assert!(ready.take_ready());
        }
    }

    #[test]
    fn independent_boundaries_cancel_separately_and_nested_calls_inherit() {
        let (ready, waker) = Readiness::new();
        // SAFETY: the test owns all invocation states and releases children first.
        unsafe {
            let parent = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            let first = hew_coro_state_new(waker.descriptor(), hew_coro_state_token(parent));
            let second = hew_coro_state_new(waker.descriptor(), hew_coro_state_token(parent));
            let mut grandchild_storage = std::mem::MaybeUninit::uninit();
            let grandchild = grandchild_storage.as_mut_ptr();
            hew_coro_state_init_child(grandchild, first);
            hew_coro_state_cancel(first);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_state_is_cancelled(first), 1);
            assert_eq!(hew_coro_state_is_cancelled(grandchild), 1);
            assert_eq!(hew_coro_state_is_cancelled(parent), 0);
            assert_eq!(hew_coro_state_is_cancelled(second), 0);
            hew_coro_state_free(grandchild);
            hew_coro_state_free(first);
            hew_coro_state_cancel(parent);
            assert!(ready.take_ready());
            assert_eq!(hew_coro_state_is_cancelled(second), 1);
            hew_coro_state_free(second);
            hew_coro_state_free(parent);
        }
    }

    #[test]
    fn terminal_completion_cannot_be_republished_or_resumed_as_a_yield() {
        let (_, waker) = Readiness::new();
        // SAFETY: locally owned invocation and valid descriptor.
        unsafe {
            let state = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            assert_eq!(hew_coro_state_publish(state, CoroStatus::Yielded as i32), 1);
            assert_eq!(
                hew_coro_state_publish(state, CoroStatus::Complete as i32),
                0
            );
            assert_eq!(hew_coro_state_resume_yield(state), 1);
            assert_eq!(
                hew_coro_state_publish(state, CoroStatus::Complete as i32),
                1
            );
            assert_eq!(hew_coro_state_resume_yield(state), 0);
            assert_eq!(hew_coro_state_publish(state, CoroStatus::Fault as i32), 0);
            assert_eq!(hew_coro_state_status(state), CoroStatus::Complete as i32);
            hew_coro_state_free(state);
        }
    }

    #[test]
    fn detached_cleanup_keeps_its_caller_but_not_its_cancellation_or_waker() {
        let (caller_ready, caller_waker) = Readiness::new();
        let (ready, waker) = Readiness::new();
        // SAFETY: locally owned states are freed after their last use.
        unsafe {
            let alone = hew_coro_state_detached_cleanup(std::ptr::null(), waker.descriptor());
            assert_eq!(hew_coro_state_is_cancelled(alone), 0);
            hew_coro_state_free(alone);

            let caller = hew_coro_state_new(caller_waker.descriptor(), std::ptr::null_mut());
            (*caller).execution_mut().actor_message_type = 7;
            hew_cancel_token_cancel(hew_coro_state_token(caller), 1);
            assert!(caller_ready.take_ready());
            let cleanup = hew_coro_state_detached_cleanup(caller, waker.descriptor());
            assert_eq!((*cleanup).execution().actor_message_type, 7);
            assert_eq!(hew_coro_state_is_cancelled(cleanup), 0);
            (*cleanup).execution().waker.wake();
            assert!(ready.take_ready());
            assert!(!caller_ready.take_ready());
            hew_coro_state_free(cleanup);
            hew_coro_state_free(caller);
        }
    }

    #[test]
    fn fused_owned_state_tears_down_lexical_layers_and_shares_lazy_budget() {
        let (ready, waker) = Readiness::new();
        // SAFETY: locally owned states, tokens, and live readiness waker.
        unsafe {
            let parent = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            // Create children before parent ever touches safepoint budget.
            let cleanup = hew_coro_state_cleanup_child(parent);
            let waiter = wait_child(parent, waker.descriptor(), false);
            let mut op = operation_child(&*parent);

            let parent_budget = hew_coro_safepoint_budget(parent, 100);
            let cleanup_budget = hew_coro_safepoint_budget(cleanup, 200);
            let waiter_budget = hew_coro_safepoint_budget(waiter, 300);
            let op_budget = hew_coro_safepoint_budget(&raw mut op, 400);
            assert_eq!(parent_budget, cleanup_budget);
            assert_eq!(parent_budget, waiter_budget);
            assert_eq!(parent_budget, op_budget);
            assert_eq!(*parent_budget, 100);

            // Enter two lexical token layers and free without explicit leave.
            let lex1 = hew_cancel_token_new_child(hew_coro_state_token(parent));
            let lex2 = hew_cancel_token_new_child(lex1);
            hew_coro_state_enter_token(parent, lex1);
            hew_coro_state_enter_token(parent, lex2);
            hew_cancel_token_cancel(lex2, crate::fault::HEW_FAULT_CANCELLED);
            assert!(ready.take_ready());

            hew_coro_state_free(parent);
            // Detached cleanup/operation/wait children remain live after parent teardown.
            assert_eq!(*cleanup_budget, 100);
            hew_coro_state_free(waiter);
            hew_coro_state_free(cleanup);
            drop(op);
            hew_cancel_token_release(lex2);
            hew_cancel_token_release(lex1);

            // Null-parent wait_child skips observer allocation when token is null.
            let standalone = wait_child(std::ptr::null(), waker.descriptor(), false);
            assert_eq!(hew_coro_state_is_cancelled(standalone), 0);
            hew_coro_state_free(standalone);
        }
    }
}
