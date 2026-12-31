//! Polls in ordinary functions on native targets, and parking a turn there.
//!
//! A loop or a recursive call in an ordinary (non-resumable) function counts
//! a per-thread budget down ([`hew_cabi::HewPoll`]) and calls
//! [`hew_stackful_poll`] when it runs out. The poll observes cancellation of
//! the innermost resumable invocation, and when other work is waiting it
//! parks the turn: the worker switches off the turn's pooled stack with every
//! frame kept, runs other work, and later resumes the turn on the same
//! thread.
//!
//! A turn parks only where nothing but generated code and the scheduler's
//! own turn machinery lies on its stack, and only outside the runtime's
//! thread-bound critical sections. A poll anywhere else, such as in a
//! callback the runtime runs, refreshes the budget and observes cancellation
//! but does not park. The thread-local state that belongs to the turn rather
//! than the thread goes with it: [`TurnLocals`] takes it at the park and puts
//! it back at the resume.

use std::cell::Cell;
use std::sync::atomic::{AtomicU32, Ordering};

use hew_cabi::HewPoll;

use crate::coro_state::HewCoroState;

#[path = "turn_poll_wait.rs"]
mod wait;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use wait::WorkerInbox;
pub use wait::{
    hew_stackful_close_enter, hew_stackful_close_leave, hew_stackful_publish,
    hew_stackful_suppress, hew_stackful_wait, hew_stackful_wait_begin, hew_stackful_wait_end,
};
pub(crate) use wait::{next_ticket, take_wait_park, wake_waiting_turn, Deliver, WaitSignal};
#[cfg(all(test, hew_stack_switch))]
pub(crate) use wait::{test_park_on_wait, test_wait_signal};

#[cfg(not(any(target_arch = "wasm32", miri)))]
unsafe extern "C" {
    fn hew_poll_slots() -> *mut HewPoll;
}

/// This thread's poll state.
#[cfg(not(any(target_arch = "wasm32", miri)))]
fn slots() -> *mut HewPoll {
    // SAFETY: the C accessor returns the calling thread's live slot.
    unsafe { hew_poll_slots() }
}

// Neither Miri nor wasm32 can call the C TLS accessor. Use the Rust
// thread-local slot for the same invocation and wait bookkeeping.
#[cfg(any(target_arch = "wasm32", miri))]
fn slots() -> *mut HewPoll {
    thread_local! {
        static SLOTS: std::cell::UnsafeCell<HewPoll> = const {
            std::cell::UnsafeCell::new(HewPoll { budget: 0, suppressed: 0, state: std::ptr::null_mut() })
        };
    }
    SLOTS.with(std::cell::UnsafeCell::get)
}

/// The poll state of one thread, for a look from another at whether the code
/// it runs is inside a deferred action.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct ThreadPoll(*mut HewPoll);

impl ThreadPoll {
    pub(crate) fn current() -> Self {
        Self(slots())
    }

    pub(crate) fn from_raw(slots: *mut HewPoll) -> Self {
        Self(slots)
    }

    pub(crate) fn into_raw(self) -> *mut HewPoll {
        self.0
    }

    /// Whether that thread runs a deferred action now.
    ///
    /// # Safety
    /// The thread has not ended.
    pub(crate) unsafe fn runs_deferred_action(self) -> bool {
        if self.0.is_null() {
            return false;
        }
        // SAFETY: the slot lives as long as its thread. Generated code writes
        // the aligned word with relaxed atomic stores.
        let suppressed = unsafe { AtomicU32::from_ptr(&raw mut (*self.0).suppressed) };
        suppressed.load(Ordering::Relaxed) != 0
    }
}

thread_local! {
    /// Turns this thread has parked and not yet resumed. A poll parks only
    /// when other work is waiting, and these are waiting.
    static PARKED_HERE: Cell<usize> = const { Cell::new(0) };
}

/// Record that this thread now holds one more, or one fewer, parked turn.
pub(crate) fn note_parked(delta: isize) {
    PARKED_HERE.with(|count| count.set(count.get().saturating_add_signed(delta)));
}

/// The innermost resumable invocation running on this thread, which the
/// ordinary code it calls belongs to, or null.
pub(crate) fn published_invocation() -> *mut HewCoroState {
    // SAFETY: this thread's own slot.
    unsafe { (*slots()).state.cast() }
}

/// Make `state` the invocation this thread's ordinary code belongs to,
/// returning the one it replaces.
pub(crate) fn publish_invocation(state: *mut HewCoroState) -> *mut HewCoroState {
    // SAFETY: this thread's own slot.
    unsafe { std::mem::replace(&mut (*slots()).state, state.cast()).cast() }
}

/// Set how many deferred regions this thread's code is inside. Another thread
/// may read it: see [`ThreadPoll`].
fn set_suppressed(count: u32) {
    // SAFETY: this thread's own aligned slot, which only this thread writes.
    unsafe { AtomicU32::from_ptr(&raw mut (*slots()).suppressed) }.store(count, Ordering::Relaxed);
}

/// Count a deferred region that ordinary code on this thread enters or leaves.
pub(crate) fn suppress(change: i32) {
    // SAFETY: this thread's own slot.
    let count = unsafe { (*slots()).suppressed };
    set_suppressed(count.wrapping_add_signed(change));
}

/// Whether the code running on this thread is inside a deferred region, its
/// own or one of the resumable function it runs for.
pub(crate) fn suppressed() -> bool {
    // SAFETY: this thread's own slot.
    let slots = unsafe { &*slots() };
    let state = slots.state.cast::<HewCoroState>();
    // SAFETY: a published invocation is live while its body runs.
    slots.suppressed != 0 || !state.is_null() && unsafe { crate::coro_state::suppressed(state) }
}

/// Clear the poll state a nested root left behind, and give the code that
/// entered the root its own back.
pub(crate) fn leave_root(outer: (u32, *mut HewCoroState)) {
    settle();
    // SAFETY: this thread's own slot.
    unsafe { (*slots()).state = outer.1.cast() };
    set_suppressed(outer.0);
}

/// The poll state of the code about to enter a root.
pub(crate) fn enter_root() -> (u32, *mut HewCoroState) {
    // SAFETY: this thread's own slot.
    let slots = unsafe { &*slots() };
    (slots.suppressed, slots.state.cast())
}

/// Clear the poll state a turn left behind, between turns.
pub(crate) fn settle() {
    // SAFETY: this thread's own slot; no generated frame is live.
    unsafe { (*slots()).state = std::ptr::null_mut() };
    set_suppressed(0);
}

/// Rarely non-empty thread-local state carried across a park out of line so
/// `TurnState` stays small on parked fiber stacks without allocating when all
/// cold slots are empty.
///
/// A slow path must create this box (via [`with_rare_mut`]) in order to write
/// any rare slot, so `Option<Box<TurnLocalsRare>>` is its own presence flag:
/// a park moves a single pointer and cannot drift out of sync with a side
/// bitmask.
pub(crate) struct TurnLocalsRare {
    pub(crate) dispatch_swaps: Vec<crate::execution_context::ReplyChannelSwap>,
    pub(crate) last_error: Option<std::ffi::CString>,
    pub(crate) stream_error: crate::stream_error::LastStreamError,
    pub(crate) write_committed: i64,
    pub(crate) parse_errors: std::collections::HashMap<
        crate::parse_error_slot::ErrorSlotKind,
        crate::parse_error_slot::ErrorSlotValue,
    >,
    pub(crate) spans: Vec<Span>,
    /// Faults held by armed release sinks, keyed by 1-based sink depth
    /// (innermost last). The depth counter itself lives on [`TurnStateSlots`]
    /// so fault-free releases never allocate [`TurnLocalsRare`].
    pub(crate) release_sink_faults: Vec<(u32, i32, *mut crate::fault::HewFault)>,
    pub(crate) adopting: Vec<std::sync::Arc<crate::actor::AdoptionHold>>,
    /// Dispatch crash-cleanup scopes beyond the two inline slots on
    /// [`TurnStateSlots`].
    pub(crate) cleanup_overflow: Vec<*mut crate::cont::CrashCleanupRegistry>,
}

impl TurnLocalsRare {
    fn empty() -> Self {
        Self {
            dispatch_swaps: Vec::new(),
            last_error: None,
            stream_error: crate::stream_error::LastStreamError::empty(),
            write_committed: 0,
            parse_errors: std::collections::HashMap::new(),
            spans: Vec::new(),
            release_sink_faults: Vec::new(),
            adopting: Vec::new(),
            cleanup_overflow: Vec::new(),
        }
    }
}

/// Plain-value hot snapshot of a turn's thread-local state, copied whole on
/// park and resume.
#[derive(Clone, Copy)]
struct TurnHotState {
    dispatch_context: *mut crate::execution_context::HewExecutionContext,
    root: *mut crate::execution_context::HewExecutionContext,
    owner: crate::lifetime::live_actors::ActorIncarnation,
    polling_task: (usize, usize),
    cleanup_inline: [*mut crate::cont::CrashCleanupRegistry; 2],
    cleanup_inline_len: u8,
    ask_error: i32,
    release_sink_depth: u32,
    activations: u64,
    turn_code: TurnCodeCall,
}

impl TurnHotState {
    const EMPTY: Self = Self {
        dispatch_context: std::ptr::null_mut(),
        root: std::ptr::null_mut(),
        owner: crate::lifetime::live_actors::ActorIncarnation::NONE,
        polling_task: (0, 0),
        cleanup_inline: [std::ptr::null_mut(); 2],
        cleanup_inline_len: 0,
        ask_error: crate::internal::types::AskError::None as i32,
        release_sink_depth: 0,
        activations: 0,
        turn_code: TurnCodeCall {
            holder: 0,
            parks_above: 0,
            at_base: false,
        },
    };
}

/// All per-turn thread-local slots in one `needs_drop == false` struct.
///
/// Keeping every field `Copy` (with `rare` held as a raw pointer owned by
/// this slot or by a parked [`TurnLocals`]) lets `thread_local!` emit direct
/// static-TLS instructions with no per-access destructor state check and no
/// `RefCell` borrow flag on hot fields. Thread-exit reclamation for threads
/// that allocate `rare` is registered lazily on the cold allocation path.
struct TurnStateSlots {
    dispatch_context: Cell<*mut crate::execution_context::HewExecutionContext>,
    root: Cell<*mut crate::execution_context::HewExecutionContext>,
    owner: Cell<crate::lifetime::live_actors::ActorIncarnation>,
    polling_task: Cell<(usize, usize)>,
    cleanup_inline: [Cell<*mut crate::cont::CrashCleanupRegistry>; 2],
    cleanup_inline_len: Cell<u8>,
    ask_error: Cell<i32>,
    release_sink_depth: Cell<u32>,
    activations: Cell<u64>,
    turn_code: Cell<TurnCodeCall>,
    /// Owned pointer to [`TurnLocalsRare`], or null when no rare slot has been
    /// written on this turn.
    rare: Cell<*mut TurnLocalsRare>,
    /// Runtime borrow discipline for `rare`: `0` unborrowed, `> 0` shared
    /// borrows, `-1` exclusive mutable borrow. Checked only on the cold path
    /// when `rare` is non-null.
    rare_borrow: Cell<i8>,
}

const _: () = assert!(!std::mem::needs_drop::<TurnStateSlots>());

impl TurnStateSlots {
    const fn empty() -> Self {
        Self {
            dispatch_context: Cell::new(std::ptr::null_mut()),
            root: Cell::new(std::ptr::null_mut()),
            owner: Cell::new(crate::lifetime::live_actors::ActorIncarnation::NONE),
            polling_task: Cell::new((0, 0)),
            cleanup_inline: [
                Cell::new(std::ptr::null_mut()),
                Cell::new(std::ptr::null_mut()),
            ],
            cleanup_inline_len: Cell::new(0),
            ask_error: Cell::new(crate::internal::types::AskError::None as i32),
            release_sink_depth: Cell::new(0),
            activations: Cell::new(0),
            turn_code: Cell::new(TurnCodeCall {
                holder: 0,
                parks_above: 0,
                at_base: false,
            }),
            rare: Cell::new(std::ptr::null_mut()),
            rare_borrow: Cell::new(0),
        }
    }

    fn take_hot(&self) -> TurnHotState {
        TurnHotState {
            dispatch_context: self.dispatch_context.replace(std::ptr::null_mut()),
            root: self.root.replace(std::ptr::null_mut()),
            owner: self
                .owner
                .replace(crate::lifetime::live_actors::ActorIncarnation::NONE),
            polling_task: self.polling_task.replace((0, 0)),
            cleanup_inline: [
                self.cleanup_inline[0].replace(std::ptr::null_mut()),
                self.cleanup_inline[1].replace(std::ptr::null_mut()),
            ],
            cleanup_inline_len: self.cleanup_inline_len.replace(0),
            ask_error: self
                .ask_error
                .replace(crate::internal::types::AskError::None as i32),
            release_sink_depth: self.release_sink_depth.replace(0),
            activations: self.activations.replace(0),
            turn_code: self.turn_code.replace(TurnHotState::EMPTY.turn_code),
        }
    }

    fn restore_hot(&self, hot: TurnHotState) {
        self.dispatch_context.set(hot.dispatch_context);
        self.root.set(hot.root);
        self.owner.set(hot.owner);
        self.polling_task.set(hot.polling_task);
        self.cleanup_inline[0].set(hot.cleanup_inline[0]);
        self.cleanup_inline[1].set(hot.cleanup_inline[1]);
        self.cleanup_inline_len.set(hot.cleanup_inline_len);
        self.ask_error.set(hot.ask_error);
        self.release_sink_depth.set(hot.release_sink_depth);
        self.activations.set(hot.activations);
        self.turn_code.set(hot.turn_code);
    }
}

thread_local! {
    /// Single consolidated thread-local state of the turn currently running on
    /// this OS thread.
    static TURN_STATE: TurnStateSlots = const { TurnStateSlots::empty() };
}

/// Drops any [`TurnLocalsRare`] still attached to `TURN_STATE` when an OS
/// thread exits. Registered lazily on the cold allocation path so threads
/// whose turns stay on hot slots never touch a TLS destructor key.
struct RareThreadCleanup;

impl Drop for RareThreadCleanup {
    fn drop(&mut self) {
        let ptr = TURN_STATE.with(|slot| slot.rare.replace(std::ptr::null_mut()));
        if !ptr.is_null() {
            // SAFETY: `TURN_STATE.rare` exclusively owns the boxed allocation.
            unsafe { drop(Box::from_raw(ptr)) };
        }
    }
}

thread_local! {
    static RARE_THREAD_CLEANUP: RareThreadCleanup = const { RareThreadCleanup };
}

#[cold]
#[inline(never)]
fn arm_rare_thread_cleanup() {
    let _ = RARE_THREAD_CLEANUP.try_with(|_| {});
}

#[cold]
#[inline(never)]
fn alloc_rare() -> *mut TurnLocalsRare {
    arm_rare_thread_cleanup();
    let ptr = Box::into_raw(Box::new(TurnLocalsRare::empty()));
    let previous = TURN_STATE.with(|slot| slot.rare.replace(ptr));
    debug_assert!(
        previous.is_null(),
        "alloc_rare called when rare already set"
    );
    ptr
}

struct RareSharedGuard;

impl Drop for RareSharedGuard {
    fn drop(&mut self) {
        TURN_STATE.with(|slot| {
            let count = slot.rare_borrow.get();
            debug_assert!(count > 0);
            slot.rare_borrow.set(count - 1);
        });
    }
}

struct RareMutGuard;

impl Drop for RareMutGuard {
    fn drop(&mut self) {
        TURN_STATE.with(|slot| {
            debug_assert_eq!(slot.rare_borrow.get(), -1);
            slot.rare_borrow.set(0);
        });
    }
}

// ── Hot per-turn accessors ────────────────────────────────────────────────────

#[inline]
pub(crate) fn current_dispatch_context() -> *mut crate::execution_context::HewExecutionContext {
    TURN_STATE.with(|slot| slot.dispatch_context.get())
}

#[inline]
pub(crate) fn replace_dispatch_context(
    ctx: *mut crate::execution_context::HewExecutionContext,
) -> *mut crate::execution_context::HewExecutionContext {
    TURN_STATE.with(|slot| slot.dispatch_context.replace(ctx))
}

#[inline]
pub(crate) fn current_root_context() -> *mut crate::execution_context::HewExecutionContext {
    TURN_STATE.with(|slot| slot.root.get())
}

#[inline]
pub(crate) fn replace_root_context(
    ctx: *mut crate::execution_context::HewExecutionContext,
) -> *mut crate::execution_context::HewExecutionContext {
    TURN_STATE.with(|slot| slot.root.replace(ctx))
}

#[inline]
pub(crate) fn current_owning_actor() -> crate::lifetime::live_actors::ActorIncarnation {
    TURN_STATE.with(|slot| slot.owner.get())
}

#[inline]
pub(crate) fn replace_owning_actor(
    owner: crate::lifetime::live_actors::ActorIncarnation,
) -> crate::lifetime::live_actors::ActorIncarnation {
    TURN_STATE.with(|slot| slot.owner.replace(owner))
}

#[inline]
pub(crate) fn current_polling_task() -> (usize, usize) {
    TURN_STATE.with(|slot| slot.polling_task.get())
}

#[inline]
pub(crate) fn replace_polling_task(task: (usize, usize)) -> (usize, usize) {
    TURN_STATE.with(|slot| slot.polling_task.replace(task))
}

#[inline]
pub(crate) fn last_cleanup_scope() -> Option<*mut crate::cont::CrashCleanupRegistry> {
    if let Some(scope) = with_rare(|rare| rare.cleanup_overflow.last().copied()).flatten() {
        return Some(scope);
    }
    TURN_STATE.with(|slot| {
        let len = slot.cleanup_inline_len.get();
        if len > 0 {
            Some(slot.cleanup_inline[(len - 1) as usize].get())
        } else {
            None
        }
    })
}

#[inline]
pub(crate) fn push_cleanup_scope(scope: *mut crate::cont::CrashCleanupRegistry) {
    let pushed_inline = TURN_STATE.with(|slot| {
        let len = slot.cleanup_inline_len.get();
        if (len as usize) < slot.cleanup_inline.len() {
            slot.cleanup_inline[len as usize].set(scope);
            slot.cleanup_inline_len.set(len + 1);
            true
        } else {
            false
        }
    });
    if !pushed_inline {
        with_rare_mut(|rare| rare.cleanup_overflow.push(scope));
    }
}

#[inline]
pub(crate) fn pop_cleanup_scope() -> Option<*mut crate::cont::CrashCleanupRegistry> {
    if let Some(scope) = with_rare_mut_if_present(|rare| rare.cleanup_overflow.pop()).flatten() {
        return Some(scope);
    }
    TURN_STATE.with(|slot| {
        let len = slot.cleanup_inline_len.get();
        if len > 0 {
            let next = len - 1;
            slot.cleanup_inline_len.set(next);
            Some(slot.cleanup_inline[next as usize].get())
        } else {
            None
        }
    })
}

#[inline]
pub(crate) fn set_ask_error(err: i32) {
    TURN_STATE.with(|slot| slot.ask_error.set(err));
}

#[inline]
pub(crate) fn take_ask_error() -> i32 {
    TURN_STATE.with(|slot| {
        slot.ask_error
            .replace(crate::internal::types::AskError::None as i32)
    })
}

#[inline]
pub(crate) fn arm_release_sink() {
    TURN_STATE.with(|slot| {
        let next = slot
            .release_sink_depth
            .get()
            .checked_add(1)
            .expect("release sink nesting overflow");
        slot.release_sink_depth.set(next);
    });
}

#[inline]
pub(crate) fn disarm_release_sink() -> Option<(i32, *mut crate::fault::HewFault)> {
    let depth = TURN_STATE.with(|slot| {
        let depth = slot.release_sink_depth.get();
        if depth > 0 {
            slot.release_sink_depth.set(depth - 1);
        }
        depth
    });
    if depth == 0 {
        return None;
    }
    with_rare_mut_if_present(|rare| {
        if rare
            .release_sink_faults
            .last()
            .is_some_and(|(d, _, _)| *d == depth)
        {
            let (_, code, fault) = rare.release_sink_faults.pop()?;
            return Some((code, fault));
        }
        None
    })
    .flatten()
}

/// Record a failing `close`'s fault into the innermost armed release sink.
///
/// # Safety
/// `fault` must transfer one live, unique, non-null fault owner.
pub(crate) unsafe fn record_release_sink_fault(
    code: i32,
    fault: *mut crate::fault::HewFault,
) -> bool {
    let depth = TURN_STATE.with(|slot| slot.release_sink_depth.get());
    if depth == 0 {
        return false;
    }
    with_rare_mut(|rare| {
        if let Some((_, _, primary)) = rare
            .release_sink_faults
            .last_mut()
            .filter(|(d, _, _)| *d == depth)
        {
            // SAFETY: both owners are unique and distinct.
            *primary = unsafe { crate::fault::hew_fault_combine(*primary, fault) };
        } else {
            rare.release_sink_faults.push((depth, code, fault));
        }
    });
    true
}

#[inline]
pub(crate) fn add_activations_here(delta: i64) {
    TURN_STATE.with(|slot| {
        let current = slot.activations.get();
        let next = if delta >= 0 {
            current + delta.cast_unsigned()
        } else {
            current - delta.unsigned_abs()
        };
        slot.activations.set(next);
    });
}

#[cfg(test)]
pub(crate) fn activations_here_for_test() -> u64 {
    TURN_STATE.with(|slot| slot.activations.get())
}

#[cfg(unix)]
#[inline]
fn get_turn_code() -> TurnCodeCall {
    TURN_STATE.with(|slot| slot.turn_code.get())
}

#[inline]
fn set_turn_code(call: TurnCodeCall) {
    TURN_STATE.with(|slot| slot.turn_code.set(call));
}

#[inline]
fn replace_turn_code(call: TurnCodeCall) -> TurnCodeCall {
    TURN_STATE.with(|slot| slot.turn_code.replace(call))
}

// ── Rare per-turn accessors ───────────────────────────────────────────────────

/// Read the rare state if this turn has populated any rare slot.
#[inline]
pub(crate) fn with_rare<R>(f: impl FnOnce(&TurnLocalsRare) -> R) -> Option<R> {
    let ptr = TURN_STATE.with(|slot| slot.rare.get());
    if ptr.is_null() {
        return None;
    }
    TURN_STATE.with(|slot| {
        let count = slot.rare_borrow.get();
        assert!(count >= 0, "turn rare locals already mutably borrowed");
        slot.rare_borrow.set(count + 1);
    });
    let _guard = RareSharedGuard;
    // SAFETY: `ptr` is non-null, exclusively owned by `TURN_STATE.rare`, and
    // `RareSharedGuard` guarantees no `&mut` alias exists for this call.
    Some(f(unsafe { &*ptr }))
}

/// Read the rare state without panicking if `TURN_STATE.rare` is already
/// mutably borrowed.
#[cfg(unix)]
#[inline]
fn try_with_rare<R>(f: impl FnOnce(Option<&TurnLocalsRare>) -> R) -> Option<R> {
    let ptr = TURN_STATE.with(|slot| slot.rare.get());
    if ptr.is_null() {
        return Some(f(None));
    }
    let acquired = TURN_STATE.with(|slot| {
        let count = slot.rare_borrow.get();
        if count < 0 {
            return false;
        }
        slot.rare_borrow.set(count + 1);
        true
    });
    if !acquired {
        return None;
    }
    let _guard = RareSharedGuard;
    // SAFETY: `ptr` is non-null and `RareSharedGuard` guarantees shared access.
    Some(f(Some(unsafe { &*ptr })))
}

/// Mutate the rare state, creating the box on first write.
#[inline]
pub(crate) fn with_rare_mut<R>(f: impl FnOnce(&mut TurnLocalsRare) -> R) -> R {
    let mut ptr = TURN_STATE.with(|slot| slot.rare.get());
    if ptr.is_null() {
        ptr = alloc_rare();
    }
    TURN_STATE.with(|slot| {
        assert_eq!(
            slot.rare_borrow.get(),
            0,
            "turn rare locals already borrowed"
        );
        slot.rare_borrow.set(-1);
    });
    let _guard = RareMutGuard;
    // SAFETY: `ptr` is non-null, exclusively owned by `TURN_STATE.rare`, and
    // `RareMutGuard` guarantees exclusive mutable access for this call.
    f(unsafe { &mut *ptr })
}

/// Mutate the rare state only when already allocated (no allocation when
/// clearing or popping an already-empty turn).
#[inline]
pub(crate) fn with_rare_mut_if_present<R>(f: impl FnOnce(&mut TurnLocalsRare) -> R) -> Option<R> {
    let ptr = TURN_STATE.with(|slot| slot.rare.get());
    if ptr.is_null() {
        return None;
    }
    TURN_STATE.with(|slot| {
        assert_eq!(
            slot.rare_borrow.get(),
            0,
            "turn rare locals already borrowed"
        );
        slot.rare_borrow.set(-1);
    });
    let _guard = RareMutGuard;
    // SAFETY: `ptr` is non-null, exclusively owned by `TURN_STATE.rare`, and
    // `RareMutGuard` guarantees exclusive mutable access for this call.
    Some(f(unsafe { &mut *ptr }))
}

/// The thread-local state of a turn, carried across a park.
struct TurnLocals {
    poll: HewPoll,
    hot: TurnHotState,
    rare: Option<Box<TurnLocalsRare>>,
}

impl TurnLocals {
    /// Take the turn's state, leaving the thread as it is between turns.
    #[inline(never)]
    fn take() -> Self {
        // SAFETY: this thread's own slot.
        let poll = unsafe {
            let slots = slots();
            HewPoll {
                budget: (*slots).budget,
                suppressed: (*slots).suppressed,
                state: std::mem::replace(&mut (*slots).state, std::ptr::null_mut()),
            }
        };
        set_suppressed(0);
        let (hot, rare_ptr) = TURN_STATE.with(|slot| {
            debug_assert_eq!(
                slot.rare_borrow.get(),
                0,
                "turn parked while rare locals were borrowed"
            );
            (slot.take_hot(), slot.rare.replace(std::ptr::null_mut()))
        });
        let rare = if rare_ptr.is_null() {
            None
        } else {
            // SAFETY: `TURN_STATE.rare` transferred sole ownership of the box.
            Some(unsafe { Box::from_raw(rare_ptr) })
        };
        Self { poll, hot, rare }
    }

    /// Put the turn's state back on the thread that resumed it.
    #[inline(never)]
    fn restore(self) {
        // SAFETY: this thread's own slot.
        unsafe {
            let slots = slots();
            (*slots).budget = self.poll.budget;
            (*slots).state = self.poll.state;
        }
        set_suppressed(self.poll.suppressed);
        let rare_ptr = match self.rare {
            Some(boxed) => {
                arm_rare_thread_cleanup();
                Box::into_raw(boxed)
            }
            None => std::ptr::null_mut(),
        };
        let previous = TURN_STATE.with(|slot| {
            debug_assert_eq!(
                slot.rare_borrow.get(),
                0,
                "turn resumed while rare locals were borrowed"
            );
            slot.restore_hot(self.hot);
            slot.rare.replace(rare_ptr)
        });
        if !previous.is_null() {
            // SAFETY: `TURN_STATE.rare` exclusively owned the replaced box.
            unsafe { drop(Box::from_raw(previous)) };
        }
    }
}

/// Whether the runtime holds no thread-bound critical section that another
/// turn on this thread could enter.
fn outside_critical_sections() -> bool {
    !crate::stack_limit::unwinding()
        && !crate::fault::crash_in_progress()
        && !crate::cont::crash_cleanup_draining()
        && !crate::signal::finalizing()
        && !crate::release_walker::walking()
        && !crate::machine_emit::thread_queue_busy()
        && !crate::tracing::remote_source_active()
        && !crate::actor_native::wait_graph::selecting()
}

/// Frames a park inspects at first; a deeper turn walks again with a larger
/// buffer.
#[cfg(unix)]
const PARK_FRAME_LIMIT: usize = 256;

/// The most frames a turn's stack can hold: every frame keeps at least a
/// 16-byte aligned return address.
#[cfg(unix)]
const PARK_FRAME_MAX: usize = crate::stack_limit::HEW_STACK_BYTES / 16;

#[cfg(unix)]
struct FrameWalk {
    pcs: Vec<usize>,
    cfas: Vec<usize>,
    generated: Vec<bool>,
}

#[cfg(unix)]
thread_local! {
    /// The worker's frame-walk buffers (return addresses, CFAs, and generated-
    /// frame flags). They live on the heap, not on the turn's stack: a parked
    /// stack keeps every page it touched resident, and the walk runs on each
    /// park.
    static FRAME_WALK: std::cell::RefCell<FrameWalk> = std::cell::RefCell::new(FrameWalk {
        pcs: vec![0; PARK_FRAME_LIMIT],
        cfas: vec![0; PARK_FRAME_LIMIT],
        generated: Vec::with_capacity(PARK_FRAME_LIMIT),
    });
}

/// The generated code that called into the runtime.
#[derive(Clone, Copy, Debug)]
#[cfg_attr(
    not(unix),
    expect(dead_code, reason = "only a turn that can park reads it")
)]
pub(crate) struct Caller {
    /// Its frame pointer. Generated functions always keep one.
    frame: usize,
    /// Where the runtime call returns to.
    returns_to: usize,
}

/// Define a runtime function's body as `$inner`, passing it the function's own
/// first argument and its [`Caller`]. The caller's frame pointer is known only
/// on entry, before compiled Rust may use its register for something else.
#[cfg(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")))]
macro_rules! with_caller {
    ($inner:path, $argument:ident) => {{
        #[cfg(target_arch = "x86_64")]
        std::arch::naked_asm!(
            "mov rsi, rbp",
            "mov rdx, qword ptr [rsp]",
            "jmp {}",
            sym $inner
        );
        #[cfg(target_arch = "aarch64")]
        std::arch::naked_asm!("mov x1, x29", "mov x2, x30", "b {}", sym $inner);
    }};
}
#[cfg(not(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64"))))]
macro_rules! with_caller {
    ($inner:path, $argument:ident) => {
        // SAFETY: forwarded from the caller.
        unsafe { $inner($argument, 0, 0) }
    };
}
use with_caller;

/// The innermost open [`TurnCode`] of this thread's turn.
#[derive(Clone, Copy, Debug, Default)]
#[cfg_attr(
    not(unix),
    expect(dead_code, reason = "only a turn that can park reads it")
)]
struct TurnCodeCall {
    /// An address in the frame that holds it, or zero without one.
    holder: usize,
    /// Where generated code returns to that frame, once a full frame walk
    /// found that a turn may park above it. Zero until then.
    parks_above: usize,
    /// Whether no generated code lies beneath the holder.
    at_base: bool,
}

/// Return addresses a thread remembers: a dispatch has one for messages and
/// one for lifecycle hooks.
#[cfg(unix)]
const BASE_RETURNS: usize = 2;

thread_local! {
    /// Where generated code returns to a holder that was at the base of its
    /// turn, as full frame walks on this thread found them.
    #[cfg(unix)]
    static RETURNS_TO_BASE: Cell<[usize; BASE_RETURNS]> = const { Cell::new([0; BASE_RETURNS]) };
}

/// Held by the turn machinery while it runs a turn's generated code, so that
/// a park need not walk the whole stack each time.
///
/// The function that opens it calls the generated code itself. A run of
/// generated frames that returns there therefore belongs to the innermost
/// holder: any other call from that function would have opened its own. What
/// lies beneath the holder cannot change before it returns, so one walk
/// answers for every park of the call. With a [`TurnBase`] nothing generated
/// lies beneath it at all, and one walk that finds the return address answers
/// for every later call.
///
/// [`TurnBase`]: crate::fiber::TurnBase
pub(crate) struct TurnCode {
    outer: TurnCodeCall,
    _thread_bound: std::marker::PhantomData<*mut ()>,
}

impl TurnCode {
    #[expect(
        clippy::inline_always,
        reason = "the recorded address must lie in the caller's frame"
    )]
    #[inline(always)]
    pub(crate) fn open(base: Option<&crate::fiber::TurnBase>) -> Self {
        Self {
            outer: replace_turn_code(TurnCodeCall {
                holder: stack_pointer(),
                parks_above: 0,
                at_base: base.is_some(),
            }),
            _thread_bound: std::marker::PhantomData,
        }
    }
}

impl Drop for TurnCode {
    fn drop(&mut self) {
        set_turn_code(self.outer);
    }
}

/// Follow the frame pointers of an unbroken run of generated frames from
/// `caller`, and return where the outermost one returns to. Each step reads a
/// record that a generated function wrote, never one of other code. Records
/// outside `stack`, or out of order, end the walk without an answer.
#[cfg(unix)]
fn end_of_generated_frames(
    caller: Caller,
    stack: std::ops::Range<usize>,
    generated: impl Fn(usize) -> bool,
) -> Option<usize> {
    const WORD: usize = std::mem::size_of::<usize>();
    let Caller {
        mut frame,
        mut returns_to,
    } = caller;
    let mut low = stack.start;
    while generated(returns_to) {
        if !frame.is_multiple_of(WORD) || frame < low || frame.checked_add(2 * WORD)? > stack.end {
            return None;
        }
        low = frame + 2 * WORD;
        // SAFETY: both words lie on this thread's stack above its stack
        // pointer.
        (frame, returns_to) =
            unsafe { (*(frame as *const usize), *((frame + WORD) as *const usize)) };
    }
    // A zero return address is the end of a stack, never a place in a holder.
    (low != stack.start && returns_to != 0).then_some(returns_to)
}

/// Whether every frame between this poll and the base of the turn's stack is
/// generated code, apart from the turn machinery beneath all of it and the
/// runtime calls that vouch for themselves with a [`ParkThrough`]: no other
/// runtime or foreign frame sits between two generated frames, as it would
/// for an arbitrary callback.
///
/// Walking the whole stack answers this. What an earlier walk found about the
/// open [`TurnCode`] usually answers it from the generated frames alone.
#[cfg(unix)]
fn only_generated_frames_above_the_turn(caller: Caller) -> bool {
    let returns_to = end_of_generated_frames(
        caller,
        stack_pointer()..crate::signal::stack::current().high,
        |pc| crate::symtab_abi::generated_at(pc.wrapping_sub(1)),
    );
    let call = get_turn_code();
    if returns_to.is_some_and(|returns_to| {
        returns_to == call.parks_above
            || call.at_base && RETURNS_TO_BASE.get().contains(&returns_to)
    }) {
        debug_assert!(
            walk_the_turn(call.holder).may_park,
            "a park the full walk refuses"
        );
        return true;
    }
    let walk = walk_the_turn(call.holder);
    if let Some(parks_above) = walk
        .returns_to_holder
        .filter(|held| walk.may_park && returns_to == Some(*held))
    {
        set_turn_code(TurnCodeCall {
            parks_above,
            ..call
        });
        if call.at_base {
            let [recent, _] = RETURNS_TO_BASE.get();
            RETURNS_TO_BASE.set([parks_above, recent]);
        }
    }
    walk.may_park
}

/// What a walk of the whole stack found.
#[cfg(unix)]
struct Walk {
    /// The answer to [`only_generated_frames_above_the_turn`].
    may_park: bool,
    /// Where the generated frames return to, if they are one unbroken run that
    /// the holder of the open [`TurnCode`] called.
    returns_to_holder: Option<usize>,
}

#[cfg(unix)]
#[inline(never)]
fn walk_the_turn(holder: usize) -> Walk {
    const REFUSED: Walk = Walk {
        may_park: false,
        returns_to_holder: None,
    };
    FRAME_WALK.with(|walk| {
        let Ok(mut walk) = walk.try_borrow_mut() else {
            return REFUSED;
        };
        let FrameWalk {
            pcs,
            cfas,
            generated,
        } = &mut *walk;
        loop {
            // Skip the capture and this function; the poll's own frames come
            // before the first generated frame.
            let count = crate::signal::capture_current_frames(2, pcs, cfas);
            if count < pcs.len() {
                let (pcs, cfas) = (&pcs[..count], &cfas[..count]);
                return Walk {
                    may_park: frames_above_the_turn_may_park(pcs, cfas, generated),
                    returns_to_holder: returns_to_holder(generated, pcs, cfas, cfa_shift(), holder),
                };
            }
            if pcs.len() >= PARK_FRAME_MAX {
                return REFUSED;
            }
            let len = (pcs.len() * 16).min(PARK_FRAME_MAX);
            pcs.resize(len, 0);
            cfas.resize(len, 0);
        }
    })
}

#[cfg(unix)]
fn frames_above_the_turn_may_park(
    pcs: &[usize],
    cfas: &[usize],
    generated: &mut Vec<bool>,
) -> bool {
    generated.clear();
    generated.extend(
        pcs.iter()
            .map(|pc| crate::symtab_abi::generated_at(pc.wrapping_sub(1))),
    );
    let shift = cfa_shift();
    try_with_rare(|rare| {
        let spans = rare.map_or(&[][..], |rare| rare.spans.as_slice());
        frames_may_park(generated, cfas, spans, shift)
    })
    .unwrap_or(false)
}

/// Where an unbroken run of generated frames returns to, if `holder` lies in
/// that frame. Generated frames separated by a [`ParkThrough`] call are not one
/// run: that call ends before the turn does.
#[cfg(any(unix, test))]
fn returns_to_holder(
    generated: &[bool],
    pcs: &[usize],
    cfas: &[usize],
    shift: Option<usize>,
    holder: usize,
) -> Option<usize> {
    let shift = shift?;
    let first = generated.iter().position(|generated| *generated)?;
    let after = generated.iter().rposition(|generated| *generated)? + 1;
    let unbroken = generated[first..after].iter().all(|generated| *generated);
    let held = (*cfas.get(after + shift - 1)?..*cfas.get(after + shift)?).contains(&holder);
    (unbroken && held).then(|| pcs[after])
}

#[cfg(not(unix))]
fn only_generated_frames_above_the_turn(_caller: Caller) -> bool {
    false
}

/// The frame walk's verdict, innermost frame first: past the poll's own
/// frames, each run of runtime frames between two generated frames must be
/// one [`ParkThrough`] span, and the runtime frames under the outermost
/// generated frame are the turn machinery.
#[cfg(any(unix, test))]
fn frames_may_park(
    generated: &[bool],
    cfas: &[usize],
    spans: &[Span],
    shift: Option<usize>,
) -> bool {
    let Some(first) = generated.iter().position(|generated| *generated) else {
        // No generated frame: the poll is not Hew code's.
        return false;
    };
    let Some(last) = generated.iter().rposition(|generated| *generated) else {
        return false;
    };
    let mut index = first;
    while index < last {
        if generated[index] {
            index += 1;
            continue;
        }
        // A run of runtime frames `index..end`, called by generated frame
        // `end` and calling generated frame `index - 1`.
        let end = (index..last).find(|at| generated[*at]).unwrap_or(last);
        // Frame `i` occupies the stack from its callee's CFA up to its own.
        let Some(shift) = shift else {
            return false;
        };
        // A frame's lowest address is its callee's CFA, the stack pointer it
        // had when it made the call.
        let contains = |frame: usize, address: usize| {
            cfas[frame + shift - 1] <= address && address < cfas[frame + shift]
        };
        let vouched = spans.iter().any(|span| {
            span.call != 0
                && (index..end).any(|frame| contains(frame, span.call))
                && contains(end - 1, span.entry)
        });
        if !vouched {
            return false;
        }
        index = end;
    }
    true
}

/// Where the unwinder reports each frame's CFA in a frame walk: 0 when entry
/// `i` is frame `i`'s own, 1 when it is its callee's (libgcc reports the
/// CFA it has before stepping into the frame). Found once, by walking two
/// known frames; `None` when the walk matches neither, and then no turn
/// parks through a runtime call.
#[cfg(unix)]
fn cfa_shift() -> Option<usize> {
    static SHIFT: std::sync::OnceLock<Option<usize>> = std::sync::OnceLock::new();
    *SHIFT.get_or_init(|| {
        #[inline(never)]
        fn inner(anchor: usize) -> Option<usize> {
            let mut pcs = [0_usize; 4];
            let mut cfas = [0_usize; 4];
            // Skip the capture: entry 0 is this frame, entry 1 the caller's.
            let count = crate::signal::capture_current_frames(1, &mut pcs, &mut cfas);
            (0..2).find(|shift| {
                count > shift + 1 && cfas[*shift] <= anchor && anchor < cfas[shift + 1]
            })
        }
        #[inline(never)]
        fn outer() -> Option<usize> {
            std::hint::black_box(inner(stack_pointer()))
        }
        outer()
    })
}

/// The stack pointer of the frame this is inlined into: an address in that
/// frame, wherever the compiler or a sanitizer places its locals. `ASan`,
/// for one, moves address-taken locals onto a heap-allocated fake stack.
#[expect(
    clippy::inline_always,
    reason = "the register read must happen in the caller's frame"
)]
#[inline(always)]
fn stack_pointer() -> usize {
    let sp: usize;
    #[cfg(target_arch = "x86_64")]
    // SAFETY: reads the stack pointer register and touches nothing else.
    unsafe {
        std::arch::asm!("mov {}, rsp", out(reg) sp, options(nomem, nostack, preserves_flags));
    }
    #[cfg(target_arch = "aarch64")]
    // SAFETY: as above.
    unsafe {
        std::arch::asm!("mov {}, sp", out(reg) sp, options(nomem, nostack, preserves_flags));
    }
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        // Only native stackful targets park; elsewhere no span is consulted.
        sp = 0;
    }
    sp
}

/// A runtime call that runs generated code and stays correct while that code
/// parks the turn beneath it: it holds no thread-bound state across the
/// call, and nothing but the turn itself resumes it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Span {
    /// An address in the vouching runtime call's outermost frame.
    entry: usize,
    /// An address in the frame that calls the generated code, while it does.
    call: usize,
}

/// Lets a poll in the generated code a runtime call runs park the turn
/// through that call. The caller opens it in its outermost frame and makes
/// each call into generated code through [`ParkThrough::call`].
pub(crate) struct ParkThrough {
    depth: usize,
    _thread_bound: std::marker::PhantomData<*mut ()>,
}

impl ParkThrough {
    /// Open the span in the calling frame, which must be the outermost frame
    /// of the runtime call: inlined, the stack pointer read here is that
    /// frame's.
    #[expect(
        clippy::inline_always,
        reason = "the span's entry must be the caller's stack pointer"
    )]
    #[inline(always)]
    pub(crate) fn open() -> Self {
        let entry = stack_pointer();
        let depth = with_rare_mut(|rare| {
            rare.spans.push(Span { entry, call: 0 });
            rare.spans.len()
        });
        Self {
            depth,
            _thread_bound: std::marker::PhantomData,
        }
    }

    /// Run `call`, which enters generated code.
    #[inline(never)]
    pub(crate) fn call<R>(&self, call: impl FnOnce() -> R) -> R {
        let address = stack_pointer();
        let previous =
            with_rare_mut(|rare| std::mem::replace(&mut rare.spans[self.depth - 1].call, address));
        let result = call();
        with_rare_mut(|rare| rare.spans[self.depth - 1].call = previous);
        result
    }
}

impl Drop for ParkThrough {
    fn drop(&mut self) {
        with_rare_mut_if_present(|rare| {
            debug_assert_eq!(rare.spans.len(), self.depth);
            rare.spans.truncate(self.depth - 1);
        });
    }
}

/// Whether the running turn's stack may be switched away from here: outside
/// the runtime's thread-bound critical sections, and with only generated
/// code and vouching runtime calls above the turn.
fn may_park_here(caller: Caller) -> bool {
    outside_critical_sections() && only_generated_frames_above_the_turn(caller)
}

/// Run a turn, or resume one, with this thread's turn state set aside. The
/// single-thread driver runs turns from within another turn's wait, such as
/// a root's: the turn starts from a thread between turns, and the state it
/// parks with is its own, never the waiting turn's.
pub(crate) fn between_turns<R>(turn: impl FnOnce() -> R) -> R {
    /// Gives the thread its state back however the turn ends.
    struct SetAside(Option<TurnLocals>);
    impl Drop for SetAside {
        fn drop(&mut self) {
            if let Some(outer) = self.0.take() {
                outer.restore();
            }
        }
    }
    let _outer = SetAside(Some(TurnLocals::take()));
    turn()
}

/// Whether this thread holds parked turns waiting to resume.
pub(crate) fn parked_here() -> bool {
    PARKED_HERE.with(Cell::get) != 0
}

/// Whether work besides the running turn waits for this thread.
fn other_work_waits() -> bool {
    crate::platform::executor::has_runnable_work()
}

/// Park the running turn if it may. Returns whether it parked (and has since
/// been resumed).
fn park_turn(caller: Caller) -> bool {
    if !crate::fiber::can_yield() || !may_park_here(caller) {
        return false;
    }
    crate::turn_wait::mark_yielded(true);
    let locals = TurnLocals::take();
    let parked = crate::fiber::park();
    locals.restore();
    crate::turn_wait::mark_yielded(false);
    parked
}

/// Settle an ordinary function's spent poll budget: refill it, observe
/// cancellation, and park the turn when other work waits.
///
/// Returns 0 to continue, or the fault code of the cancellation the poll
/// observed.
///
/// # Safety
/// Called by generated code on the thread whose poll state it counted down;
/// a published resumable invocation in that state is live.
#[cold]
#[no_mangle]
#[cfg_attr(
    all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")),
    unsafe(naked)
)]
pub unsafe extern "C" fn hew_stackful_poll(budget: u32) -> i32 {
    with_caller!(poll, budget)
}

#[cold]
unsafe extern "C" fn poll(budget: u32, frame: usize, returns_to: usize) -> i32 {
    // SAFETY: this thread's own slot.
    let slots = unsafe { &mut *slots() };
    slots.budget = i32::try_from(budget).unwrap_or(i32::MAX);
    let state = slots.state.cast::<HewCoroState>();
    if suppressed() {
        return 0;
    }
    #[cfg(not(target_arch = "wasm32"))]
    if crate::hew_node::admission::expired() {
        return crate::fault::HEW_FAULT_DEADLINE;
    }
    crate::driver::safepoint_tick();
    crate::program_end::reach_safepoint();
    // SAFETY: a published invocation is live while its body runs.
    let code = unsafe { observe_cancellation(state) };
    if code != 0 {
        return code;
    }
    if other_work_waits() && park_turn(Caller { frame, returns_to }) {
        // Cancellation can arrive while the turn is parked; observe it
        // immediately on resume (HEW-SPEC-2026 §9), matching coroutine
        // safepoints.
        // SAFETY: `park_turn` restores the turn's live invocation.
        return unsafe { observe_cancellation(state) };
    }
    0
}

/// Check for a latched actor stop or invocation cancellation, marking the
/// process root as having yielded when it observes one.
///
/// # Safety
/// A non-null `state` is a live invocation.
unsafe fn observe_cancellation(state: *mut HewCoroState) -> i32 {
    crate::actor_native::poll_turn_stop();
    // SAFETY: forwarded from caller.
    let code = unsafe { cancellation(state) };
    if code != 0 && crate::coro_root::current_context_is_process_root() {
        crate::program_end::main_yielded();
    }
    code
}

/// Whether the running code is cancelled and has yet to reach the safepoint
/// that says so. Cleanup, which runs to its end, never is.
pub(crate) fn cancellation_is_pending() -> bool {
    // SAFETY: a published invocation is live while its body runs.
    !suppressed() && unsafe { cancellation(published_invocation()) } != 0
}

/// Whether a request on `token` cancels the running code. It doesn't cancel
/// cleanup: a deferred region ignores requests, and a release runs under a
/// token of its own.
pub(crate) fn cancelled_through(token: *const crate::cancel_token::HewCancellationToken) -> bool {
    if suppressed() {
        return false;
    }
    let state = published_invocation();
    let running = if state.is_null() {
        let context = crate::execution_context::current_context();
        // SAFETY: an installed context is live for the dispatch.
        unsafe { context.as_ref() }.map_or(std::ptr::null_mut(), |context| context.cancel_token)
    } else {
        // SAFETY: a published invocation is live while its body runs.
        unsafe { crate::coro_state::hew_coro_state_token(state) }
    };
    // SAFETY: the running code holds its token, which retains its ancestry.
    unsafe { crate::cancel_token::descends_from(running, token) }
}

/// The fault code of a cancellation the running code observes, or 0.
///
/// # Safety
/// A non-null `state` is a live invocation.
unsafe fn cancellation(state: *mut HewCoroState) -> i32 {
    if !state.is_null() {
        // SAFETY: the caller keeps the published invocation live.
        return unsafe {
            if crate::coro_state::hew_coro_state_is_cancelled(state) != 0 {
                crate::coro_state::hew_coro_state_cancel_code(state)
            } else {
                0
            }
        };
    }
    let context = crate::execution_context::current_context();
    if context.is_null() {
        return 0;
    }
    // SAFETY: an installed context and its token are live for the dispatch.
    unsafe {
        let token = (*context).cancel_token;
        if !token.is_null() && crate::cancel_token::hew_cancel_token_is_requested(token) != 0 {
            crate::coro_state::cancellation_code(crate::cancel_token::cancel_token_reason(token))
        } else {
            0
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{frames_may_park, returns_to_holder, Span};

    #[cfg(unix)]
    #[test]
    fn a_frame_pointer_walk_stops_at_the_first_other_frame() {
        use super::{end_of_generated_frames, Caller};
        // Addresses below 100 are generated code. Three frames, the outermost
        // called from 100, whose own record must not be read.
        let mut stack = [0_usize; 8];
        let at = |word: usize| stack.as_ptr() as usize + word * size_of::<usize>();
        let records = [(0, at(2), 11), (2, at(5), 12), (5, 1, 100)];
        let (start, end) = (at(0), at(8));
        for (word, next, returns_to) in records {
            stack[word] = next;
            stack[word + 1] = returns_to;
        }
        let walk = |frame, returns_to, stack| {
            end_of_generated_frames(Caller { frame, returns_to }, stack, |pc| {
                (1..100).contains(&pc)
            })
        };
        assert_eq!(walk(start, 10, start..end), Some(100));
        // The caller itself is not generated code.
        assert_eq!(walk(start, 200, start..end), None);
        // A record outside the stack, and a frame pointer into its middle.
        assert_eq!(walk(start, 10, start..end - 16), None);
        assert_eq!(walk(start + 1, 10, start..end), None);
        // The end of the stack returns nowhere.
        stack[6] = 0;
        std::hint::black_box(&mut stack);
        assert_eq!(walk(start, 10, start..end), None);
        // A chain that turns back.
        stack[2] = start;
        std::hint::black_box(&mut stack);
        assert_eq!(walk(start, 10, start..end), None);
    }

    #[test]
    fn only_an_unbroken_run_that_the_holder_called_is_remembered() {
        const PCS: [usize; 6] = [10, 11, 12, 13, 14, 15];
        let held = |generated: &[bool], holder| {
            returns_to_holder(generated, &PCS, &CFAS[..6], Some(0), holder)
        };
        let run = [false, true, true, false, false, false];
        // Frame 3 owns the addresses from frame 2's CFA up to its own.
        assert_eq!(held(&run, 300), Some(13));
        assert_eq!(held(&run, 399), Some(13));
        // The holder is further out: another function called the run.
        assert_eq!(held(&run, 400), None);
        assert_eq!(held(&run, 0), None);
        // A runtime call splits the generated frames.
        let split = [false, true, false, true, false, false];
        assert_eq!(held(&split, 450), None);
        assert_eq!(held(&[false; 6], 300), None);
        assert_eq!(returns_to_holder(&run, &PCS, &CFAS[..6], None, 300), None);
        // Reported one entry later.
        assert_eq!(
            returns_to_holder(&run, &PCS, &CFAS[..6], Some(1), 400),
            Some(13)
        );
    }

    #[cfg(unix)]
    #[test]
    fn the_frame_walk_places_each_cfa() {
        assert!(super::cfa_shift().is_some());
    }

    // Frames innermost first, with CFAs rising towards the base of the stack.
    const CFAS: [usize; 8] = [100, 200, 300, 400, 500, 600, 700, 800];

    #[test]
    fn generated_frames_over_the_turn_machinery_park() {
        let generated = [false, true, true, true, false, false];
        assert!(frames_may_park(&generated, &CFAS[..6], &[], Some(0)));
    }

    #[test]
    fn a_poll_outside_generated_code_does_not_park() {
        assert!(!frames_may_park(
            &[false, false, false],
            &CFAS[..3],
            &[],
            Some(0)
        ));
    }

    #[test]
    fn a_runtime_callback_between_generated_frames_does_not_park() {
        let generated = [false, true, false, true, false];
        assert!(!frames_may_park(&generated, &CFAS[..5], &[], Some(0)));
    }

    #[test]
    fn a_vouching_runtime_call_lets_the_turn_park_through_it() {
        // Frames 2..4 are the runtime call: it entered in frame 3 and calls
        // back from frame 2.
        let generated = [false, true, false, false, true, false];
        let span = Span {
            entry: 350,
            call: 250,
        };
        assert!(frames_may_park(&generated, &CFAS[..6], &[span], Some(0)));
        // Where the walk reports each frame's callee's CFA, the same frames
        // read one entry later.
        let shifted = Span {
            entry: 450,
            call: 350,
        };
        assert!(frames_may_park(&generated, &CFAS[..6], &[shifted], Some(1)));
        // A walk whose reporting is unknown parks through no runtime call.
        assert!(!frames_may_park(&generated, &CFAS[..6], &[span], None));
    }

    /// Spans are opened at a frame's stack pointer, which is its callee's
    /// CFA: the lowest address the frame owns.
    #[test]
    fn a_span_at_a_frames_stack_pointer_vouches_for_it() {
        let generated = [false, true, false, false, true, false];
        let span = Span {
            entry: 300,
            call: 200,
        };
        assert!(frames_may_park(&generated, &CFAS[..6], &[span], Some(0)));
        // The stack pointer of the frame below the run is not in the run.
        let below = Span {
            entry: 300,
            call: 100,
        };
        assert!(!frames_may_park(&generated, &CFAS[..6], &[below], Some(0)));
    }

    #[test]
    fn a_span_vouches_only_for_its_own_frames() {
        let generated = [false, true, false, false, true, false];
        // Entered below the run's outermost frame: an unvouched runtime frame
        // sits above it.
        let inner = Span {
            entry: 250,
            call: 250,
        };
        assert!(!frames_may_park(&generated, &CFAS[..6], &[inner], Some(0)));
        // A span on another stack, or not calling back now.
        let elsewhere = Span {
            entry: 5_000,
            call: 4_000,
        };
        let idle = Span {
            entry: 350,
            call: 0,
        };
        assert!(!frames_may_park(
            &generated,
            &CFAS[..6],
            &[elsewhere, idle],
            Some(0)
        ));
    }

    #[cfg(not(any(target_arch = "wasm32", miri)))]
    #[test]
    fn fresh_thread_poll_budget_matches_safepoint_budget() {
        let initial = std::thread::spawn(|| {
            // SAFETY: fresh thread's own poll state initialized by `stack_limit.c`.
            unsafe { (*super::slots()).budget }
        })
        .join()
        .expect("spawn poll budget reader thread");
        let expected: i32 = env!("HEW_SAFEPOINT_BUDGET")
            .parse()
            .expect("HEW_SAFEPOINT_BUDGET fits i32");
        assert_eq!(initial, expected);
    }

    #[cfg(not(target_arch = "wasm32"))]
    struct TurnSlotSpec {
        owner_id: u64,
        polling_task: (usize, usize),
        cleanup_scope_addr: usize,
        ask_error: crate::internal::types::AskError,
        activations: i64,
        outer_reply_addr: usize,
        driver_reply_addr: usize,
        last_error: &'static str,
        stream_msg: &'static str,
        stream_errno: i32,
        stream_kind: i32,
        write_committed: i64,
        parse_kind: crate::parse_error_slot::ErrorSlotKind,
        parse_errno: i64,
        parse_msg: &'static str,
        span: Span,
        fault_code: i32,
        replaces: bool,
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn assert_thread_turn_state_clear() {
        assert!(crate::execution_context::current_context().is_null());
        assert!(super::current_root_context().is_null());
        assert!(super::current_owning_actor().is_none());
        assert_eq!(super::current_polling_task(), (0, 0));
        assert!(super::last_cleanup_scope().is_none());
        assert_eq!(
            crate::actor::actor_ask_take_last_error_raw(),
            crate::internal::types::AskError::None as i32
        );
        assert_eq!(super::activations_here_for_test(), 0);
        assert_eq!(
            crate::execution_context::reply_channel_swap_stack_depth(),
            0
        );
        assert!(crate::hew_last_error().is_null());
        assert!(!crate::stream_error::hew_stream_has_error());
        assert_eq!(crate::stream_error::hew_stream_last_write_committed(), 0);
        assert!(
            crate::parse_error_slot::get_error(crate::parse_error_slot::ErrorSlotKind::Json)
                .is_none()
        );
        assert!(
            crate::parse_error_slot::get_error(crate::parse_error_slot::ErrorSlotKind::Yaml)
                .is_none()
        );
        assert!(super::with_rare(|_| ()).is_none());
    }

    /// Populate every hot and rare turn-local slot according to `spec`.
    #[cfg(not(target_arch = "wasm32"))]
    fn populate_all_turn_slots(
        spec: &TurnSlotSpec,
        ctx: *mut crate::execution_context::HewExecutionContext,
        hold: &std::sync::Arc<crate::actor::AdoptionHold>,
    ) {
        use std::ffi::c_void;

        // Hot slots.
        let _ = crate::execution_context::set_current_context(ctx);
        let _ = super::replace_root_context(ctx);
        let _ = super::replace_owning_actor(
            crate::lifetime::live_actors::ActorIncarnation::from_parts(
                spec.owner_id,
                crate::lifetime::local_handles::HewLocalPidId::INVALID,
            ),
        );
        let _ = super::replace_polling_task(spec.polling_task);
        // Push 3 cleanup scopes so both the two inline slots and rare overflow
        // (`TurnLocalsRare::cleanup_overflow`) are populated and carried across
        // every park and cross-worker resume.
        super::push_cleanup_scope(
            spec.cleanup_scope_addr as *mut crate::cont::CrashCleanupRegistry,
        );
        super::push_cleanup_scope(
            (spec.cleanup_scope_addr + 8) as *mut crate::cont::CrashCleanupRegistry,
        );
        super::push_cleanup_scope(
            (spec.cleanup_scope_addr + 16) as *mut crate::cont::CrashCleanupRegistry,
        );
        crate::actor::record_ask_error(spec.ask_error);
        super::add_activations_here(spec.activations);

        // Rare slot 1: dispatch_swaps.
        crate::execution_context::hew_context_reply_channel_swap_push(
            spec.driver_reply_addr as *mut c_void,
        );
        // Rare slot 2: last_error.
        crate::set_last_error(spec.last_error);
        // Rare slot 3: stream_error.
        crate::stream_error::restore_operation_error(
            spec.stream_msg.to_owned(),
            spec.stream_errno,
            spec.stream_kind,
            true,
        );
        // Rare slot 4: write_committed.
        crate::stream_error::set_last_write_committed(spec.write_committed);
        // Rare slot 5: parse_errors (ctx.actor is null so it uses the turn slot).
        crate::parse_error_slot::set_error_with_errno(
            spec.parse_kind,
            spec.parse_errno,
            spec.parse_msg,
        );
        // Rare slot 6: spans.
        super::with_rare_mut(|rare| rare.spans.push(spec.span));
        // Rare slot 7: release_sink_depth + release_sink_faults (outer with fault,
        // inner fault-free to exercise depth tracking).
        crate::release_walker::arm_release_sink();
        let fault = crate::fault::hew_fault_new(spec.fault_code);
        // SAFETY: `fault` is a fresh unique fault owner transferred to the sink.
        assert!(unsafe { crate::release_walker::held_fault(spec.fault_code, fault) });
        crate::release_walker::arm_release_sink();
        // Rare slot 8: adopting.
        let adopting = hold.enter();
        std::mem::forget(adopting);
    }

    /// Non-destructively assert every hot and rare slot still matches `spec`.
    #[cfg(not(target_arch = "wasm32"))]
    fn assert_all_turn_slots_intact(
        spec: &TurnSlotSpec,
        ctx: *mut crate::execution_context::HewExecutionContext,
        hold: &std::sync::Arc<crate::actor::AdoptionHold>,
    ) {
        use std::ffi::c_void;

        assert_eq!(crate::execution_context::current_context(), ctx);
        assert_eq!(super::current_root_context(), ctx);
        assert_eq!(super::current_owning_actor().actor_id(), spec.owner_id);
        assert_eq!(super::current_polling_task(), spec.polling_task);
        assert_eq!(
            super::last_cleanup_scope(),
            Some((spec.cleanup_scope_addr + 16) as *mut crate::cont::CrashCleanupRegistry)
        );
        assert_eq!(
            super::activations_here_for_test(),
            spec.activations.cast_unsigned()
        );
        assert_eq!(
            crate::execution_context::reply_channel_swap_stack_depth(),
            1
        );
        assert_eq!(
            // SAFETY: `ctx` is live for the duration of the turn.
            unsafe { (*ctx).reply_channel },
            spec.driver_reply_addr as *mut c_void
        );
        let err_ptr = crate::hew_last_error();
        assert!(!err_ptr.is_null());
        assert_eq!(
            // SAFETY: `hew_last_error` returns a live NUL-terminated string.
            unsafe { std::ffi::CStr::from_ptr(err_ptr) }
                .to_str()
                .expect("utf8"),
            spec.last_error
        );
        assert!(crate::stream_error::hew_stream_has_error());
        assert_eq!(
            super::with_rare(|rare| rare.write_committed),
            Some(spec.write_committed)
        );
        assert_eq!(
            crate::parse_error_slot::get_error(spec.parse_kind).as_deref(),
            Some(spec.parse_msg)
        );
        assert_eq!(
            crate::parse_error_slot::get_errno(spec.parse_kind),
            spec.parse_errno
        );
        assert_eq!(
            super::with_rare(|rare| rare.spans.clone()),
            Some(vec![spec.span])
        );
        assert!(super::with_rare(|rare| {
            rare.adopting.len() == 1 && std::sync::Arc::ptr_eq(&rare.adopting[0], hold)
        })
        .unwrap_or(false));
    }

    /// Consume and verify every hot and rare slot, leaving the thread clean.
    #[cfg(not(target_arch = "wasm32"))]
    fn drain_and_verify_all_turn_slots(
        spec: &TurnSlotSpec,
        ctx: *mut crate::execution_context::HewExecutionContext,
        hold: &std::sync::Arc<crate::actor::AdoptionHold>,
    ) {
        use std::ffi::c_void;

        assert_all_turn_slots_intact(spec, ctx, hold);

        assert_eq!(
            crate::actor::actor_ask_take_last_error_raw(),
            spec.ask_error as i32
        );
        crate::execution_context::hew_context_reply_channel_swap_pop();
        assert_eq!(
            // SAFETY: `ctx` is live for the duration of the turn.
            unsafe { (*ctx).reply_channel },
            spec.outer_reply_addr as *mut c_void
        );
        assert_eq!(
            crate::execution_context::reply_channel_swap_stack_depth(),
            0
        );
        crate::hew_clear_error();
        assert!(crate::hew_last_error().is_null());

        assert!(crate::stream_error::hew_stream_last_offload_started());
        assert_eq!(
            crate::stream_error::take_last_error_kind_and_errno(),
            (spec.stream_kind, spec.stream_errno)
        );
        assert_eq!(
            crate::stream_error::take_last_error().as_deref(),
            Some(spec.stream_msg)
        );
        assert_eq!(
            crate::stream_error::hew_stream_last_write_committed(),
            spec.write_committed
        );

        crate::parse_error_slot::clear_error(spec.parse_kind);
        assert!(crate::parse_error_slot::get_error(spec.parse_kind).is_none());

        assert_eq!(
            super::with_rare_mut_if_present(|rare| rare.spans.pop()).flatten(),
            Some(spec.span)
        );

        // Inner sink had no fault; outer sink held `spec.fault_code`.
        assert!(crate::release_walker::disarm_release_sink().is_none());
        let (code, fault) = crate::release_walker::disarm_release_sink()
            .expect("outer release sink holds its fault");
        assert_eq!(code, spec.fault_code);
        // SAFETY: `disarm_release_sink` transferred ownership of `fault`.
        unsafe {
            assert_eq!(crate::fault::hew_fault_code(fault), spec.fault_code);
            crate::fault::hew_fault_drop(fault);
        }

        let popped_hold = super::with_rare_mut_if_present(|rare| rare.adopting.pop()).flatten();
        assert!(popped_hold
            .as_ref()
            .is_some_and(|h| std::sync::Arc::ptr_eq(h, hold)));

        assert_eq!(
            super::pop_cleanup_scope(),
            Some((spec.cleanup_scope_addr + 16) as *mut crate::cont::CrashCleanupRegistry)
        );
        assert_eq!(
            super::pop_cleanup_scope(),
            Some((spec.cleanup_scope_addr + 8) as *mut crate::cont::CrashCleanupRegistry)
        );
        assert_eq!(
            super::pop_cleanup_scope(),
            Some(spec.cleanup_scope_addr as *mut crate::cont::CrashCleanupRegistry)
        );
        assert!(super::pop_cleanup_scope().is_none());
        super::add_activations_here(-spec.activations);
        let _ = super::replace_polling_task((0, 0));
        let _ = super::replace_owning_actor(crate::lifetime::live_actors::ActorIncarnation::NONE);
        let _ = super::replace_root_context(std::ptr::null_mut());
        let _ = crate::execution_context::set_current_context(std::ptr::null_mut());
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn two_turn_specs() -> (TurnSlotSpec, TurnSlotSpec) {
        (
            TurnSlotSpec {
                owner_id: 101,
                polling_task: (0x1110, 0x1111),
                cleanup_scope_addr: 0x2010,
                ask_error: crate::internal::types::AskError::MailboxFull,
                activations: 7,
                outer_reply_addr: 0x3010,
                driver_reply_addr: 0x3020,
                last_error: "turn-a-last-error",
                stream_msg: "turn-a-stream-error",
                stream_errno: 11,
                stream_kind: crate::stream_error::IO_ERROR_KIND_NOT_FOUND,
                write_committed: 4096,
                parse_kind: crate::parse_error_slot::ErrorSlotKind::Json,
                parse_errno: 41,
                parse_msg: "turn-a-json-parse",
                span: Span {
                    entry: 0x4010,
                    call: 0x4020,
                },
                fault_code: 301,
                replaces: false,
            },
            TurnSlotSpec {
                owner_id: 202,
                polling_task: (0x2220, 0x2221),
                cleanup_scope_addr: 0x2020,
                ask_error: crate::internal::types::AskError::Timeout,
                activations: 13,
                outer_reply_addr: 0x3110,
                driver_reply_addr: 0x3120,
                last_error: "turn-b-last-error",
                stream_msg: "turn-b-stream-error",
                stream_errno: 22,
                stream_kind: crate::stream_error::IO_ERROR_KIND_TIMED_OUT,
                write_committed: 8192,
                parse_kind: crate::parse_error_slot::ErrorSlotKind::Yaml,
                parse_errno: 52,
                parse_msg: "turn-b-yaml-parse",
                span: Span {
                    entry: 0x5010,
                    call: 0x5020,
                },
                fault_code: 302,
                replaces: true,
            },
        )
    }

    #[cfg(hew_stack_switch)]
    #[test]
    fn two_turns_with_every_rare_slot_park_alternately_on_one_worker() {
        use std::ffi::c_void;

        // Run on a clean dedicated worker thread so ambient test TLS cannot interfere.
        std::thread::spawn(|| {
            let (spec_a, spec_b) = two_turn_specs();
            let mut ctx_a = Box::new(crate::execution_context::HewExecutionContext {
                reply_channel: spec_a.outer_reply_addr as *mut c_void,
                ..crate::execution_context::HewExecutionContext::default()
            });
            let mut ctx_b = Box::new(crate::execution_context::HewExecutionContext {
                reply_channel: spec_b.outer_reply_addr as *mut c_void,
                ..crate::execution_context::HewExecutionContext::default()
            });
            let hold_a =
                std::sync::Arc::new(crate::actor::AdoptionHold::new(None, spec_a.replaces));
            let hold_b =
                std::sync::Arc::new(crate::actor::AdoptionHold::new(None, spec_b.replaces));

            let first_ctx = &raw mut *ctx_a;
            let second_ctx = &raw mut *ctx_b;

            let run_one =
                |spec: &TurnSlotSpec,
                 ctx_ptr: *mut crate::execution_context::HewExecutionContext,
                 hold: &std::sync::Arc<crate::actor::AdoptionHold>| {
                    populate_all_turn_slots(spec, ctx_ptr, hold);
                    // First park.
                    let locals = super::TurnLocals::take();
                    assert!(crate::fiber::park());
                    locals.restore();
                    assert_all_turn_slots_intact(spec, ctx_ptr, hold);
                    // Second park.
                    let locals = super::TurnLocals::take();
                    assert!(crate::fiber::park());
                    locals.restore();
                    drain_and_verify_all_turn_slots(spec, ctx_ptr, hold);
                    // Drop empty rare box on turn completion by taking and discarding.
                    let _ = super::TurnLocals::take();
                };

            let crate::fiber::Turn::Parked(turn_a) =
                crate::fiber::run_turn(|_| run_one(&spec_a, first_ctx, &hold_a))
            else {
                panic!("turn A should park first time");
            };
            assert_thread_turn_state_clear();

            let crate::fiber::Turn::Parked(turn_b) =
                crate::fiber::run_turn(|_| run_one(&spec_b, second_ctx, &hold_b))
            else {
                panic!("turn B should park first time");
            };
            assert_thread_turn_state_clear();

            let crate::fiber::Turn::Parked(turn_a) = turn_a.resume() else {
                panic!("turn A should park second time");
            };
            assert_thread_turn_state_clear();

            let crate::fiber::Turn::Parked(turn_b) = turn_b.resume() else {
                panic!("turn B should park second time");
            };
            assert_thread_turn_state_clear();

            assert!(matches!(turn_a.resume(), crate::fiber::Turn::Finished));
            assert_thread_turn_state_clear();

            assert!(matches!(turn_b.resume(), crate::fiber::Turn::Finished));
            assert_thread_turn_state_clear();
        })
        .join()
        .expect("worker thread panicked");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn two_turns_with_every_rare_slot_resume_on_another_worker() {
        use std::ffi::c_void;

        struct SendParked {
            locals: super::TurnLocals,
            ctx: Box<crate::execution_context::HewExecutionContext>,
            hold: std::sync::Arc<crate::actor::AdoptionHold>,
            spec: TurnSlotSpec,
        }
        // SAFETY: `ctx` and `hold` move alongside `locals` and are not accessed
        // from any other thread while in flight.
        unsafe impl Send for SendParked {}

        let worker1_id = std::thread::current().id();
        let (parked_a, parked_b) = std::thread::spawn(move || {
            assert_ne!(std::thread::current().id(), worker1_id);
            let park_worker_id = std::thread::current().id();
            let (spec_a, spec_b) = two_turn_specs();

            let mut ctx_a = Box::new(crate::execution_context::HewExecutionContext {
                reply_channel: spec_a.outer_reply_addr as *mut c_void,
                ..crate::execution_context::HewExecutionContext::default()
            });
            let hold_a =
                std::sync::Arc::new(crate::actor::AdoptionHold::new(None, spec_a.replaces));
            populate_all_turn_slots(&spec_a, &raw mut *ctx_a, &hold_a);
            let locals_a = super::TurnLocals::take();
            assert_thread_turn_state_clear();

            let mut ctx_b = Box::new(crate::execution_context::HewExecutionContext {
                reply_channel: spec_b.outer_reply_addr as *mut c_void,
                ..crate::execution_context::HewExecutionContext::default()
            });
            let hold_b =
                std::sync::Arc::new(crate::actor::AdoptionHold::new(None, spec_b.replaces));
            populate_all_turn_slots(&spec_b, &raw mut *ctx_b, &hold_b);
            let locals_b = super::TurnLocals::take();
            assert_thread_turn_state_clear();

            (
                (
                    park_worker_id,
                    SendParked {
                        locals: locals_a,
                        ctx: ctx_a,
                        hold: hold_a,
                        spec: spec_a,
                    },
                ),
                SendParked {
                    locals: locals_b,
                    ctx: ctx_b,
                    hold: hold_b,
                    spec: spec_b,
                },
            )
        })
        .join()
        .expect("parking worker thread panicked");

        let (park_worker_id, first_parked) = parked_a;
        let second_parked = parked_b;

        // Resume both turns on a brand-new second worker thread.
        std::thread::spawn(move || {
            let mut first = first_parked;
            let mut second = second_parked;
            assert_ne!(std::thread::current().id(), park_worker_id);
            assert_thread_turn_state_clear();

            first.locals.restore();
            drain_and_verify_all_turn_slots(&first.spec, &raw mut *first.ctx, &first.hold);
            let _ = super::TurnLocals::take();
            assert_thread_turn_state_clear();

            second.locals.restore();
            drain_and_verify_all_turn_slots(&second.spec, &raw mut *second.ctx, &second.hold);
            let _ = super::TurnLocals::take();
            assert_thread_turn_state_clear();
        })
        .join()
        .expect("resuming worker thread panicked");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn fault_free_hot_paths_do_not_allocate_rare_state() {
        std::thread::spawn(|| {
            assert_thread_turn_state_clear();

            crate::release_walker::arm_release_sink();
            assert!(crate::release_walker::disarm_release_sink().is_none());
            super::push_cleanup_scope(0x10 as *mut crate::cont::CrashCleanupRegistry);
            super::push_cleanup_scope(0x20 as *mut crate::cont::CrashCleanupRegistry);
            assert_eq!(
                super::pop_cleanup_scope(),
                Some(0x20 as *mut crate::cont::CrashCleanupRegistry)
            );
            assert_eq!(
                super::pop_cleanup_scope(),
                Some(0x10 as *mut crate::cont::CrashCleanupRegistry)
            );
            crate::hew_clear_error();
            crate::stream_error::set_last_write_committed(0);
            assert_eq!(crate::stream_error::hew_stream_last_write_committed(), 0);
            crate::parse_error_slot::clear_error(crate::parse_error_slot::ErrorSlotKind::Json);
            crate::execution_context::hew_context_reply_channel_swap_pop();
            crate::execution_context::reply_channel_swap_unwind();
            crate::actor::AdoptionHold::release_for_wait();

            assert!(
                super::with_rare(|_| ()).is_none(),
                "fault-free hot paths must not allocate TurnLocalsRare"
            );
        })
        .join()
        .expect("worker thread panicked");
    }
}
