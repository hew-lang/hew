//! Waits in ordinary functions, where a suspension parks the turn's stack.
//!
//! Generated code polls the operation it waits on with a wait state from
//! [`hew_stackful_wait_begin`]: a child of the published invocation that
//! shares its context and cancellation, and whose waker signals the wait.
//! While the operation is pending, [`hew_stackful_wait`] parks the turn's
//! stack. Whatever ran the turn then arms the [`WaitSignal`] with how to
//! resume it: a worker queues it for itself, the single-thread driver
//! publishes it, and a root waits on its readiness. The wake that completes
//! the operation, or cancels the invocation, delivers it there, and the
//! turn polls the operation again.
//!
//! A turn that may not park here, inside a runtime callback that does not
//! vouch for re-entry or a critical section, blocks its thread on the signal
//! instead. The single-thread driver runs other participants meanwhile.

use std::cell::RefCell;
use std::ffi::c_void;
use std::sync::Arc;
#[cfg(not(target_arch = "wasm32"))]
use std::sync::Mutex;

use crate::actor_native::wait_graph::TaskWait;
use crate::coro_state::HewCoroState;
use crate::runtime_sync::{InlineCondvar, InlineMutex};
use crate::task_scope::checked::count_active;
#[cfg(not(target_arch = "wasm32"))]
use crate::util::MutexExt;
use crate::wake::HewWaker;

/// How a parked wait resumes: run once, by the wake that ends it.
pub(crate) enum Deliver {
    /// Queue a parked turn on a scheduler worker's wait inbox.
    #[cfg(not(target_arch = "wasm32"))]
    Worker {
        inbox: Arc<WorkerInbox>,
        ticket: u64,
    },
    /// Publish a parked turn back onto the single-thread process driver.
    Driver {
        ticket: u64,
        background: Option<crate::lifetime::local_handles::HewLocalPidId>,
    },
    /// Wake a retained readiness waker (used by process roots).
    Waker(Box<crate::wake::OwnedWaker>),
    /// Callback used by unit tests.
    #[cfg(test)]
    Test(Box<dyn FnOnce() + Send>),
}

impl Deliver {
    fn run(self) {
        match self {
            #[cfg(not(target_arch = "wasm32"))]
            Self::Worker { inbox, ticket } => inbox.deliver(ticket),
            Self::Driver { ticket, background } => {
                crate::driver::publish_parked(ticket, background);
            }
            Self::Waker(waker) => (*waker).wake(),
            #[cfg(test)]
            Self::Test(callback) => callback(),
        }
    }
}

/// Where one wait of an ordinary function stands.
enum Signal {
    /// The waiting code runs and polls its operation.
    Running,
    /// A wake arrived since the code last polled.
    Woken,
    /// The turn is switching off its stack; whatever ran it arms it next.
    Parking,
    /// The turn is parked, and a wake resumes it with this.
    Armed(Deliver),
    /// The thread itself waits for the wake.
    Blocked,
}

/// A signal's state, and the record of the task whose ordinary function
/// parks or blocks on it. The stall census counts the task as waiting while
/// this signal holds the record and no wake has arrived; the resumed task
/// takes the record back, so a late wake cannot clear its next wait.
struct State {
    signal: Signal,
    task: Option<Arc<TaskWait>>,
}

/// The wake target of one wait in an ordinary function.
pub(crate) struct WaitSignal {
    state: InlineMutex<State>,
    woken: InlineCondvar,
    /// The continuation whose wait the wake withdraws first.
    waiter: crate::actor_native::wait_graph::Waiter,
}

impl std::fmt::Debug for WaitSignal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("WaitSignal").finish_non_exhaustive()
    }
}

impl WaitSignal {
    #[cfg(test)]
    fn new() -> Self {
        Self::for_waiter(crate::actor_native::wait_graph::Waiter::Outside)
    }

    fn for_waiter(waiter: crate::actor_native::wait_graph::Waiter) -> Self {
        Self {
            state: InlineMutex::new(State {
                signal: Signal::Running,
                task: None,
            }),
            woken: InlineCondvar::new(),
            waiter,
        }
    }

    /// Wake the wait: resume the parked turn, release the blocked thread, or
    /// let the running code skip its next park.
    pub(crate) fn wake(&self) {
        // A wait cycle check must not read the woken wait as pending while
        // the turn is on its way back.
        self.waiter.ready();
        let deliver = {
            let mut state = self.state.lock();
            if let Some(task) = &state.task {
                count_active(task, true);
            }
            match std::mem::replace(&mut state.signal, Signal::Woken) {
                Signal::Armed(deliver) => Some(deliver),
                Signal::Blocked => {
                    self.woken.notify_all();
                    None
                }
                Signal::Running | Signal::Woken | Signal::Parking => None,
            }
        };
        if let Some(deliver) = deliver {
            deliver.run();
        }
    }

    /// Hand the signal how to resume the turn that just parked on it.
    /// Returns `false`, dropping `deliver` outside the lock, when a wake
    /// already arrived: the turn is ready to resume now.
    pub(crate) fn arm(&self, deliver: Deliver) -> bool {
        let mut state = self.state.lock();
        if matches!(state.signal, Signal::Parking) {
            state.signal = Signal::Armed(deliver);
            true
        } else {
            drop(state);
            drop(deliver);
            false
        }
    }

    /// Start parking, unless a wake already arrived.
    fn begin_park(&self) -> bool {
        let mut state = self.state.lock();
        if matches!(state.signal, Signal::Woken) {
            state.signal = Signal::Running;
            return false;
        }
        state.signal = Signal::Parking;
        Self::task_waits(&mut state);
        true
    }

    /// Consume a wake, if one arrived. The turn that resumes runs again, so
    /// its task no longer waits here.
    fn take_wake(&self) -> bool {
        let mut state = self.state.lock();
        let task = Self::task_runs(&mut state);
        let woken = matches!(state.signal, Signal::Woken);
        if woken {
            state.signal = Signal::Running;
        }
        drop(state);
        drop(task);
        woken
    }

    /// Wait on this thread until a wake arrives.
    fn block(&self) {
        let mut state = self.state.lock();
        if !matches!(state.signal, Signal::Woken) {
            state.signal = Signal::Blocked;
            Self::task_waits(&mut state);
            while !matches!(state.signal, Signal::Woken) {
                self.woken.wait(&mut state);
            }
        }
        state.signal = Signal::Running;
        let task = Self::task_runs(&mut state);
        drop(state);
        drop(task);
    }

    /// Count the task polling this code as waiting on the signal, under its
    /// lock. Only a wait that parks or blocks pays for this.
    fn task_waits(state: &mut State) {
        if let Some(task) = crate::actor_native::wait_graph::polled_task() {
            count_active(&task, false);
            state.task = Some(task);
        }
    }

    /// The task runs again: withdraw its wait if no wake did, and hand back
    /// its record for the caller to release outside the lock.
    fn task_runs(state: &mut State) -> Option<Arc<TaskWait>> {
        let task = state.task.take()?;
        count_active(&task, true);
        Some(task)
    }

    /// Clear any leftover wake before reusing an exclusively-owned wait signal
    /// on the turn's next wait.
    fn reset_for_reuse(&self) {
        let mut state = self.state.lock();
        debug_assert!(
            state.task.is_none(),
            "reused wait signal still holds a task record"
        );
        state.signal = Signal::Running;
    }

    /// A waker whose holders each keep a reference to `signal`.
    fn descriptor(signal: &Arc<Self>) -> HewWaker {
        HewWaker {
            context: Arc::as_ptr(signal).cast_mut().cast(),
            wake: wake_signal,
            retain: retain_signal,
            release: release_signal,
        }
    }
}

unsafe extern "C" fn wake_signal(context: *mut c_void) {
    // SAFETY: every descriptor holder retains the signal.
    unsafe { &*context.cast::<WaitSignal>() }.wake();
}

unsafe extern "C" fn retain_signal(context: *mut c_void) {
    // SAFETY: an existing descriptor reference keeps the allocation live.
    unsafe { Arc::increment_strong_count(context.cast::<WaitSignal>()) };
}

unsafe extern "C" fn release_signal(context: *mut c_void) {
    // SAFETY: each retained descriptor transfers one reference here.
    unsafe { Arc::decrement_strong_count(context.cast::<WaitSignal>()) };
}

thread_local! {
    /// The wait the turn that last parked on this thread parked for. Taken
    /// by whatever ran the turn once the switch returns to it.
    static PARKED_FOR: RefCell<Option<Arc<WaitSignal>>> = const { RefCell::new(None) };
}

/// The wait a turn that just parked waits on, or `None` when it parked to
/// yield at a poll.
pub(crate) fn take_wait_park() -> Option<Arc<WaitSignal>> {
    PARKED_FOR.with(RefCell::take)
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn test_wait_signal() -> Arc<WaitSignal> {
    Arc::new(WaitSignal::new())
}

#[cfg(all(test, hew_stack_switch))]
pub(crate) fn test_park_on_wait(signal: &Arc<WaitSignal>) -> bool {
    if !signal.begin_park() {
        return false;
    }
    park(signal);
    true
}

/// Wake the turn of `actor` if it waits in an ordinary function, so that it
/// observes the end or turn cancellation asked of it.
pub(crate) fn wake_waiting_turn(actor: &crate::actor::HewActor) {
    if let Some(native) = actor.native.as_ref() {
        native.turn.wake_waiting();
    }
}

/// Borrow the signal behind a wait state from [`hew_stackful_wait_begin`]
/// without touching its reference count.
///
/// # Safety
/// `state` is live for the returned borrow.
unsafe fn signal_ref<'a>(state: *const HewCoroState) -> &'a WaitSignal {
    // SAFETY: the caller keeps the state, and so its waker, live.
    let waker = unsafe { &*crate::coro_state::hew_coro_state_waker(state) };
    if waker.wake as *const () != wake_signal as *const () {
        std::process::abort();
    }
    // SAFETY: the state's waker holds a strong reference to this `WaitSignal`.
    unsafe { &*waker.context.cast::<WaitSignal>().cast_const() }
}

/// The signal behind a wait state from [`hew_stackful_wait_begin`].
///
/// # Safety
/// `state` is live.
unsafe fn signal_of(state: *const HewCoroState) -> Arc<WaitSignal> {
    // SAFETY: caller keeps `state` live through this call.
    let signal = std::ptr::from_ref(unsafe { signal_ref(state) });
    // SAFETY: the state's waker holds a reference; this takes one more.
    unsafe {
        Arc::increment_strong_count(signal);
        Arc::from_raw(signal)
    }
}

/// Whether no external operation (such as an orphaned reply channel or timer
/// from a cancelled wait) or in-flight cancellation sweep still holds a
/// reference to `state`'s [`WaitSignal`]. A wait state whose cancel token has
/// already fired is never reused, so a fired observer or late waker can never
/// spoof an exclusive count.
///
/// # Safety
/// `state` is live and exclusively owned by the current turn.
#[inline]
unsafe fn signal_is_exclusive(state: *const HewCoroState) -> bool {
    use crate::coro_state::CancelObserverState;
    // SAFETY: caller retains `state` for this read. `Exclusive` guarantees the
    // observer has no concurrent sweep clones and its token has not fired, so
    // it still accounts for exactly one extra reference to the wait signal.
    let observer_refs = match unsafe { crate::coro_state::cancel_observer_state(state) } {
        CancelObserverState::None => 0,
        CancelObserverState::Exclusive => 1,
        CancelObserverState::Shared => return false,
    };
    let expected = 1 + observer_refs;
    // SAFETY: caller keeps `state` live for this borrow.
    let signal_ptr = std::ptr::from_ref(unsafe { signal_ref(state) });
    // SAFETY: `state`'s waker keeps the `Arc<WaitSignal>` live; `ManuallyDrop`
    // reads its strong count without incrementing or decrementing it.
    let borrowed = std::mem::ManuallyDrop::new(unsafe { Arc::from_raw(signal_ptr) });
    Arc::strong_count(&borrowed) == expected
}

/// Free a heap wait state and recycle its [`WaitSignal`] block.
///
/// # Safety
/// `state` came from `wait_child` and is no longer used by any operation.
unsafe fn free_wait_state(state: *mut HewCoroState) {
    if state.is_null() {
        return;
    }
    // SAFETY: the caller hands over the live wait state it was given.
    let signal = unsafe { signal_of(state) };
    // SAFETY: the caller hands over the heap state it was given.
    unsafe { crate::coro_state::hew_coro_state_free(state) };
    // Once its operation and state are gone, nothing else normally holds the
    // signal, and the next wait on this thread reuses its block.
    crate::recycle::release_arc(&SIGNALS, signal);
}

/// One heap-allocated `HewCoroState` retained by a turn across sequential
/// stackful waits, carried in [`super::TurnHot`] (`needs_drop == false`,
/// direct static TLS) across parks and freed when the turn settles.
#[derive(Clone, Copy)]
pub(super) struct CachedWaitState {
    state: *mut HewCoroState,
    parent: *const HewCoroState,
    token: *mut crate::cancel_token::HewCancellationToken,
    uncancelled: bool,
    in_use: bool,
}

impl CachedWaitState {
    pub(super) const EMPTY: Self = Self {
        state: std::ptr::null_mut(),
        parent: std::ptr::null(),
        token: std::ptr::null_mut(),
        uncancelled: false,
        in_use: false,
    };

    pub(super) fn discard_if_idle(self) {
        if !self.state.is_null() && !self.in_use {
            // SAFETY: an idle cached state belongs exclusively to this turn.
            unsafe { free_wait_state(self.state) };
        }
    }
}

pub(super) fn clear_cached_wait_state() {
    let cached = super::get_cached_wait_state();
    if !cached.state.is_null() && !cached.in_use {
        super::set_cached_wait_state(CachedWaitState::EMPTY);
        cached.discard_if_idle();
    }
}

/// Make the state an ordinary function polls one operation with while its
/// turn waits on it. Free it with [`hew_stackful_wait_end`] once the
/// operation is freed.
#[no_mangle]
pub extern "C" fn hew_stackful_wait_begin() -> *mut HewCoroState {
    let parent = crate::actor_native::ensure_direct_actor_invocation();
    let uncancelled = super::suppressed();
    // SAFETY: `parent` is null or the live published invocation for this turn.
    let token = unsafe { crate::coro_state::wait_child_token(parent, uncancelled) };
    let cached = super::get_cached_wait_state();
    if !cached.state.is_null() {
        if cached.in_use {
            let signal = crate::recycle::arc(
                &SIGNALS,
                WaitSignal::for_waiter(crate::actor_native::wait_graph::Waiter::current()),
            );
            let waker = WaitSignal::descriptor(&signal);
            // SAFETY: the published invocation is live while code that belongs
            // to it runs; the state retains the waker, which keeps the signal.
            return unsafe { crate::coro_state::wait_child(parent, &waker, uncancelled) };
        }
        if cached.parent == parent
            && cached.token == token
            && cached.uncancelled == uncancelled
            // SAFETY: `cached.state` is idle and owned by this turn.
            && unsafe {
                crate::coro_state::cancel_observer_state(cached.state)
                    != crate::coro_state::CancelObserverState::Shared
            }
            // SAFETY: `cached.state` is idle and owned by this turn.
            && unsafe { signal_ref(cached.state).waiter.is_current() }
        {
            super::set_cached_wait_state(CachedWaitState {
                in_use: true,
                ..cached
            });
            // SAFETY: `cached.state` is exclusively owned by this turn and
            // matches `(parent, token, uncancelled)`.
            unsafe {
                signal_ref(cached.state).reset_for_reuse();
                crate::coro_state::reuse_wait_child(cached.state, parent, uncancelled);
            }
            return cached.state;
        }
        super::set_cached_wait_state(CachedWaitState::EMPTY);
        cached.discard_if_idle();
    }
    let signal = crate::recycle::arc(
        &SIGNALS,
        WaitSignal::for_waiter(crate::actor_native::wait_graph::Waiter::current()),
    );
    let waker = WaitSignal::descriptor(&signal);
    // SAFETY: the published invocation is live while code that belongs to it
    // runs; the state retains the waker, which keeps the signal.
    let state = unsafe { crate::coro_state::wait_child(parent, &waker, uncancelled) };
    super::set_cached_wait_state(CachedWaitState {
        state,
        parent,
        token,
        uncancelled,
        in_use: true,
    });
    state
}

/// Whether the invocation ordinary code runs for is cancelled, as a wait
/// state from [`hew_stackful_wait_begin`] would report it: an operation that
/// completes without waiting checks this instead of making a wait state.
#[no_mangle]
pub extern "C" fn hew_stackful_cancelled() -> i32 {
    if super::suppressed() {
        return 0;
    }
    let parent = super::published_invocation();
    if !parent.is_null() {
        // SAFETY: the published invocation is live while code that belongs
        // to it runs.
        return unsafe { crate::coro_state::hew_coro_state_is_cancelled(parent) };
    }
    let context = crate::execution_context::current_context();
    // SAFETY: an installed context and its token are live for the dispatch
    // that runs this code.
    let token = unsafe { context.as_ref() }.map_or(std::ptr::null_mut(), |c| c.cancel_token);
    if token.is_null() {
        0
    } else {
        // SAFETY: the installed context retains this non-null token.
        unsafe { crate::cancel_token::hew_cancel_token_is_requested(token) }
    }
}

/// Make `state` the invocation the ordinary code that follows belongs to,
/// returning the one it replaces. A task scope opened in an ordinary
/// function publishes its own wait state while it is open, so the waits
/// and calls in its body observe the scope's cancellation; the scope's
/// close publishes the replaced invocation again.
///
/// # Safety
/// `state` is null or live until it is replaced again on this turn.
#[no_mangle]
pub unsafe extern "C" fn hew_stackful_publish(state: *mut HewCoroState) -> *mut HewCoroState {
    super::publish_invocation(state)
}

/// Enter (`1`) or leave (`-1`) a deferred region of an ordinary function,
/// where generated code has no poll slot of its own to count it in.
#[no_mangle]
pub extern "C" fn hew_stackful_suppress(change: i32) {
    super::suppress(change);
}

/// Enter an authored `close` that runs as an ordinary function: its polls
/// and waits belong to a cleanup invocation with its own cancellation, as a
/// resumable close's do, so a cancelled owner still finishes its cleanup.
/// Returns the invocation to give back to [`hew_stackful_close_leave`].
#[no_mangle]
pub extern "C" fn hew_stackful_close_enter() -> *mut HewCoroState {
    let outer = crate::actor_native::ensure_direct_actor_invocation();
    // SAFETY: the published invocation is live while code that belongs to
    // it runs; a null one has no cleanup child.
    let cleanup = unsafe { crate::coro_state::hew_coro_state_cleanup_child(outer) };
    super::publish_invocation(cleanup);
    outer
}

/// Leave an authored `close` entered with [`hew_stackful_close_enter`].
///
/// # Safety
/// `outer` is what the matching enter returned, on the same thread, and no
/// operation still uses the cleanup invocation.
#[no_mangle]
pub unsafe extern "C" fn hew_stackful_close_leave(outer: *mut HewCoroState) {
    let cleanup = super::publish_invocation(outer);
    // SAFETY: the matching enter created this heap state, or null.
    unsafe { crate::coro_state::hew_coro_state_free(cleanup) };
}

/// Free a wait state from [`hew_stackful_wait_begin`], or return it to the
/// running turn's cache when it is clean and no late external waker still
/// references its signal.
///
/// # Safety
/// `state` came from `hew_stackful_wait_begin`, and no operation still uses
/// it.
#[no_mangle]
pub unsafe extern "C" fn hew_stackful_wait_end(state: *mut HewCoroState) {
    if state.is_null() {
        return;
    }
    let cached = super::get_cached_wait_state();
    if cached.state == state {
        // SAFETY: `state` is live and exclusively owned by this turn.
        let reusable =
            unsafe { crate::coro_state::can_reuse_wait_child(state) && signal_is_exclusive(state) };
        if reusable {
            super::set_cached_wait_state(CachedWaitState {
                in_use: false,
                ..cached
            });
            return;
        }
        super::set_cached_wait_state(CachedWaitState::EMPTY);
    }
    // SAFETY: the caller hands over the live heap wait state.
    unsafe { free_wait_state(state) };
}

thread_local! {
    /// Retired wait-signal blocks, reused by the next wait on this thread.
    static SIGNALS: crate::recycle::ArcCache<WaitSignal> =
        const { crate::recycle::ArcCache::new() };
}

/// Wait until something wakes `state`: the operation polled with it, or a
/// cancellation of the invocation it belongs to. The turn's stack parks
/// meanwhile where it may, and the thread blocks where it may not. The
/// caller polls its operation and the cancellation again afterwards.
///
/// # Safety
/// `state` came from `hew_stackful_wait_begin` and is live.
#[no_mangle]
#[cfg_attr(
    all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")),
    unsafe(naked)
)]
pub unsafe extern "C" fn hew_stackful_wait(state: *mut HewCoroState) {
    super::with_caller!(wait, state);
}

unsafe extern "C" fn wait(state: *mut HewCoroState, frame: usize, returns_to: usize) {
    crate::actor::AdoptionHold::release_for_wait();
    // SAFETY: as above.
    let signal = unsafe { signal_of(state) };
    let caller = super::Caller { frame, returns_to };
    if crate::fiber::can_park() && super::may_park_here(caller) {
        if signal.begin_park() {
            park(&signal);
        } else if super::other_work_waits() {
            // What it waits on may wake it at every turn: a generator that
            // computes does at each safepoint.
            super::park_turn(caller);
        }
    } else {
        crate::turn_wait::mark_waiting(Some(Arc::clone(&signal)));
        wake_if_ended(&signal);
        let _blocks = crate::program_end::MainBlocks::begin();
        if crate::driver::active() {
            drive_until(&signal);
        } else {
            signal.block();
        }
        crate::turn_wait::mark_waiting(None);
    }
    observe_ends();
}

/// Switch off the turn's stack until the signal resumes it.
fn park(signal: &Arc<WaitSignal>) {
    crate::turn_wait::mark_waiting(Some(Arc::clone(signal)));
    wake_if_ended(signal);
    PARKED_FOR.with(|parked| *parked.borrow_mut() = Some(Arc::clone(signal)));
    let locals = super::TurnLocals::take();
    // Counted after what the turn waits on was set up, and before the turn
    // stops counting as active: see `shutdown::can_progress`.
    crate::activation::STACKS_PARKED.fetch_add(1, std::sync::atomic::Ordering::Release);
    crate::activation::note_waiting(locals.hot.activations, true);
    crate::program_end::idle_edge();
    let parked = crate::fiber::park();
    crate::activation::note_waiting(locals.hot.activations, false);
    locals.restore();
    crate::turn_wait::mark_waiting(None);
    debug_assert!(parked, "a turn that may park parks");
    // The wake that resumed the turn is consumed by its next poll.
    signal.take_wake();
}

/// On the single-thread driver, a wait that cannot park runs the other
/// participants until the wake arrives. The turn's thread state is set
/// aside meanwhile, as at a park.
fn drive_until(signal: &WaitSignal) {
    let locals = super::TurnLocals::take();
    if signal.take_wake() {
        // As where the turn parks, a wake that came first lets others run.
        if crate::driver::would_preempt() {
            crate::driver::step();
        }
    } else {
        while !signal.take_wake() {
            crate::driver::step();
        }
    }
    locals.restore();
}

/// Wake the wait at once when its turn's actor already asks the turn to end
/// in a way it has not yet observed: the end was latched before the wait was
/// marked, so it woke nothing.
fn wake_if_ended(signal: &WaitSignal) {
    let Some(actor) = crate::turn_wait::turn_actor() else {
        return;
    };
    let mailbox = actor.mailbox.cast::<crate::mailbox::HewMailbox>();
    let turn = actor
        .checked_invocation
        .load(std::sync::atomic::Ordering::Acquire);
    // SAFETY: the running turn owns the activation, which keeps the mailbox
    // and its checked invocation live.
    let unobserved = unsafe {
        crate::mailbox::mailbox_turn_cancel_pending(mailbox)
            || (!turn.is_null()
                && crate::actor_native::turn_stop_requested(actor)
                && crate::actor_native::runs_turn_body(actor, super::published_invocation())
                && !crate::coro_state::cancel_requested(turn.cast()))
    };
    if unobserved {
        signal.wake();
    }
}

/// After a wait, observe what an actor's end asked of the turn while it
/// waited: a stop request or a stall's turn cancellation cancels it, as at
/// the resume of a suspended turn.
fn observe_ends() {
    // SAFETY: a published invocation is live while its body runs.
    unsafe { crate::actor_native::poll_turn_stop(super::published_invocation()) };
    let Some(actor) = crate::turn_wait::turn_actor() else {
        return;
    };
    let mailbox = actor.mailbox.cast::<crate::mailbox::HewMailbox>();
    // SAFETY: the running turn owns the activation, its checked invocation
    // and the mailbox's consumer side.
    unsafe {
        if crate::mailbox::mailbox_take_turn_cancel(mailbox) {
            crate::actor_native::cancel_checked_turn(actor);
            crate::mailbox::mailbox_discard_queued(mailbox);
        }
    }
}

/// The wait inbox of one worker: tickets of its parked turns whose waits
/// were woken, which it resumes. Its parked turns hold frames on its own
/// pooled stacks, so they resume nowhere else.
#[cfg(not(target_arch = "wasm32"))]
#[derive(Default)]
pub(crate) struct WorkerInbox {
    woken: Mutex<Inbox>,
    pending: std::sync::atomic::AtomicBool,
}

#[cfg(not(target_arch = "wasm32"))]
#[derive(Default)]
struct Inbox {
    tickets: Vec<u64>,
    /// Notifies the worker; `None` once it has stopped.
    notify: Option<Arc<dyn Fn() + Send + Sync>>,
}

#[cfg(not(target_arch = "wasm32"))]
impl std::fmt::Debug for WorkerInbox {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("WorkerInbox")
            .field("pending", &self.has_woken())
            .finish_non_exhaustive()
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl WorkerInbox {
    /// Start delivering to a running worker, which `notify` wakes.
    pub(crate) fn open(&self, notify: Arc<dyn Fn() + Send + Sync>) {
        self.woken.lock_or_recover().notify = Some(notify);
    }

    /// Stop delivering: the worker has stopped, and keeps its parked turns.
    pub(crate) fn close(&self) {
        let mut inbox = self.woken.lock_or_recover();
        inbox.notify = None;
        inbox.tickets.clear();
        self.pending
            .store(false, std::sync::atomic::Ordering::SeqCst);
    }

    /// Queue a woken turn for the worker and wake it.
    pub(crate) fn deliver(&self, ticket: u64) {
        let inbox = &mut *self.woken.lock_or_recover();
        let Some(notify) = &inbox.notify else {
            return;
        };
        inbox.tickets.push(ticket);
        // Notified under the inbox lock: a worker that stops first closes the
        // inbox before its scheduler goes.
        crate::turn_wake_handshake::publish_and_notify(&self.pending, || notify());
    }

    /// Whether woken turns wait to be taken.
    pub(crate) fn has_woken(&self) -> bool {
        crate::turn_wake_handshake::has_pending(&self.pending)
    }

    /// Take the tickets of the woken turns into `out`, swapping buffers so
    /// both allocations are reused across wakes.
    pub(crate) fn take_woken_into(&self, out: &mut Vec<u64>) {
        out.clear();
        crate::turn_wake_handshake::drain_pending_under_lock(&self.woken, &self.pending, |inbox| {
            std::mem::swap(&mut inbox.tickets, out);
        });
    }

    /// Take the tickets of the woken turns.
    #[cfg(test)]
    pub(crate) fn take_woken(&self) -> Vec<u64> {
        let mut out = Vec::new();
        self.take_woken_into(&mut out);
        out
    }
}

/// Tickets that name parked turns, unique across the process.
pub(crate) fn next_ticket() -> u64 {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

#[cfg(test)]
mod tests {
    use super::{Deliver, WaitSignal};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;

    #[test]
    fn a_wake_before_the_park_skips_it() {
        let signal = WaitSignal::new();
        signal.wake();
        assert!(!signal.begin_park());
        assert!(!signal.take_wake());
    }

    #[test]
    fn an_armed_wait_resumes_once_on_its_wake() {
        let signal = WaitSignal::new();
        let resumed = Arc::new(AtomicUsize::new(0));
        assert!(signal.begin_park());
        let count = Arc::clone(&resumed);
        assert!(signal.arm(Deliver::Test(Box::new(move || {
            count.fetch_add(1, Ordering::SeqCst);
        }))));
        signal.wake();
        signal.wake();
        assert_eq!(resumed.load(Ordering::SeqCst), 1);
        assert!(signal.take_wake());
    }

    #[test]
    fn a_wake_while_parking_leaves_the_turn_ready() {
        let signal = WaitSignal::new();
        assert!(signal.begin_park());
        signal.wake();
        assert!(!signal.arm(Deliver::Test(Box::new(|| {
            unreachable!("the turn is ready already")
        }))));
    }

    #[test]
    fn code_outside_any_invocation_is_not_cancelled() {
        assert!(super::super::published_invocation().is_null());
        assert_eq!(super::hew_stackful_cancelled(), 0);
        let state = super::hew_stackful_wait_begin();
        // SAFETY: the state was just made and is freed once.
        unsafe {
            assert_eq!(crate::coro_state::hew_coro_state_is_cancelled(state), 0);
            super::hew_stackful_wait_end(state);
        }
        super::super::settle();
    }

    #[test]
    fn turn_reuses_heap_wait_state_across_sequential_waits_and_retires_when_shared() {
        super::super::settle();
        let first = super::hew_stackful_wait_begin();
        // Nested wait while `first` is in use allocates a distinct heap state.
        let nested = super::hew_stackful_wait_begin();
        assert_ne!(first, nested);
        // SAFETY: both states came from `hew_stackful_wait_begin`.
        unsafe {
            super::hew_stackful_wait_end(nested);
            super::hew_stackful_wait_end(first);
        }
        // Next sequential wait reuses the exact same heap `HewCoroState` and `WaitSignal`.
        let second = super::hew_stackful_wait_begin();
        assert_eq!(first, second);
        // Retain an external waker (simulating an orphaned cancelled reply
        // channel) so `hew_stackful_wait_end` must retire `second` instead of
        // caching it for a future wait.
        // SAFETY: `second` is live.
        let second_signal = unsafe { super::signal_of(second) };
        // SAFETY: `second` is live and its waker obeys `HewWaker`'s contract.
        let late_waker = unsafe {
            crate::wake::OwnedWaker::retain(&*crate::coro_state::hew_coro_state_waker(second))
        };
        // SAFETY: `second` came from `hew_stackful_wait_begin`.
        unsafe { super::hew_stackful_wait_end(second) };
        let third = super::hew_stackful_wait_begin();
        // SAFETY: `third` is live.
        let third_signal = unsafe { super::signal_of(third) };
        assert!(!Arc::ptr_eq(&second_signal, &third_signal));
        // A late wake on the orphaned waker must not wake `third`.
        late_waker.wake();
        assert!(!third_signal.take_wake());
        drop(third_signal);
        drop(second_signal);
        drop(late_waker);
        // SAFETY: `third` came from `hew_stackful_wait_begin`.
        unsafe { super::hew_stackful_wait_end(third) };

        // Once a parent's cancellation token fires, `signal_is_exclusive` must
        // refuse to cache the wait state even when no extra waker is attached.
        let (_ready, parent_waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: locally owned parent state and published invocation slot.
        unsafe {
            let parent = crate::coro_state::hew_coro_state_new(
                parent_waker.descriptor(),
                std::ptr::null_mut(),
            );
            let prev = super::hew_stackful_publish(parent);
            let cancelled = super::hew_stackful_wait_begin();
            let cancelled_signal = super::signal_of(cancelled);
            crate::coro_state::hew_coro_state_cancel(parent);
            assert!(!super::signal_is_exclusive(cancelled));
            super::hew_stackful_wait_end(cancelled);
            let fresh = super::hew_stackful_wait_begin();
            let fresh_signal = super::signal_of(fresh);
            assert!(!Arc::ptr_eq(&cancelled_signal, &fresh_signal));
            drop(fresh_signal);
            drop(cancelled_signal);
            super::hew_stackful_wait_end(fresh);
            super::hew_stackful_publish(prev);
            crate::coro_state::hew_coro_state_free(parent);
        }
        super::super::settle();
    }

    #[test]
    fn a_blocked_wait_returns_on_a_wake_from_another_thread() {
        let signal = Arc::new(WaitSignal::new());
        let waker = Arc::clone(&signal);
        let thread = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(5));
            waker.wake();
        });
        signal.block();
        thread.join().unwrap();
        assert!(!signal.take_wake());
    }

    #[test]
    fn worker_inbox_take_woken_into_reuses_both_buffers() {
        let inbox = super::WorkerInbox::default();
        inbox.open(Arc::new(|| {}));
        let mut buf = Vec::new();

        // Warm up both `inbox.tickets` and `buf`.
        inbox.deliver(1);
        inbox.take_woken_into(&mut buf);
        assert_eq!(buf, [1]);
        inbox.deliver(2);
        inbox.take_woken_into(&mut buf);
        assert_eq!(buf, [2]);

        let cap_a = buf.capacity();
        let ptr_a = buf.as_ptr();
        assert!(cap_a > 0);

        inbox.deliver(3);
        inbox.take_woken_into(&mut buf);
        assert_eq!(buf, [3]);
        let ptr_b = buf.as_ptr();
        assert_ne!(ptr_a, ptr_b);

        inbox.deliver(4);
        inbox.take_woken_into(&mut buf);
        assert_eq!(buf, [4]);
        assert_eq!(buf.as_ptr(), ptr_a);
        assert_eq!(buf.capacity(), cap_a);

        // No pending wakes leaves `buf` empty while retaining its allocation.
        inbox.take_woken_into(&mut buf);
        assert!(buf.is_empty());
        assert_eq!(buf.as_ptr(), ptr_a);
        inbox.close();
    }
}
