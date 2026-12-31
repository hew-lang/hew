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
/// `TurnLocals` stays small on parked fiber stacks without allocating when all
/// cold slots are empty.
struct TurnLocalsRare {
    dispatch_swaps: Vec<crate::execution_context::ReplyChannelSwap>,
    last_error: Option<std::ffi::CString>,
    stream_error: (crate::stream_error::LastStreamError, i64),
    parse_errors: std::collections::HashMap<
        crate::parse_error_slot::ErrorSlotKind,
        crate::parse_error_slot::ErrorSlotValue,
    >,
    spans: Vec<Span>,
    release_sinks: crate::release_walker::ParkedReleaseSinks,
    adopting: Vec<std::sync::Arc<crate::actor::AdoptionHold>>,
}

/// The thread-local state of a turn, carried across a park.
struct TurnLocals {
    poll: HewPoll,
    dispatch_context: *mut crate::execution_context::HewExecutionContext,
    root: *mut crate::execution_context::HewExecutionContext,
    owner: crate::lifetime::live_actors::ActorIncarnation,
    polling_task: (usize, usize),
    /// Kept inline because every actor handler turn holds an active dispatch
    /// crash-cleanup scope while parked.
    cleanup_scopes: crate::cont::ParkedCleanupScopes,
    ask_error: i32,
    activations: u64,
    turn_code: TurnCodeCall,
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
        let dispatch = crate::execution_context::take_for_park();
        let last_error = crate::take_last_error_for_park();
        let stream_error = crate::stream_error::take_for_park();
        let parse_errors = crate::parse_error_slot::take_for_park();
        let spans = SPANS.with(|spans| std::mem::take(&mut *spans.borrow_mut()));
        let release_sinks = crate::release_walker::take_release_sinks_for_park();
        let adopting = crate::actor::AdoptionHold::take_for_park();
        let rare = if !dispatch.swaps.is_empty()
            || last_error.is_some()
            || !stream_error.0.is_empty()
            || stream_error.1 != 0
            || !parse_errors.is_empty()
            || !spans.is_empty()
            || !release_sinks.is_empty()
            || !adopting.is_empty()
        {
            Some(Box::new(TurnLocalsRare {
                dispatch_swaps: dispatch.swaps,
                last_error,
                stream_error,
                parse_errors,
                spans,
                release_sinks,
                adopting,
            }))
        } else {
            None
        };
        Self {
            poll,
            dispatch_context: dispatch.context,
            root: crate::coro_root::take_root_for_park(),
            owner: crate::fault::take_owner_for_park(),
            polling_task: crate::task_scope::checked::executor::take_polling_task_for_park(),
            cleanup_scopes: crate::cont::take_cleanup_scopes_for_park(),
            ask_error: crate::actor::take_ask_error_for_park(),
            activations: crate::activation::take_for_park(),
            turn_code: TURN_CODE.take(),
            rare,
        }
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
        let (
            dispatch_swaps,
            last_error,
            stream_error,
            parse_errors,
            spans,
            release_sinks,
            adopting,
        ) = match self.rare {
            Some(rare) => (
                rare.dispatch_swaps,
                rare.last_error,
                rare.stream_error,
                rare.parse_errors,
                rare.spans,
                rare.release_sinks,
                rare.adopting,
            ),
            None => (
                Vec::new(),
                None,
                (crate::stream_error::LastStreamError::empty(), 0),
                std::collections::HashMap::new(),
                Vec::new(),
                Vec::new(),
                Vec::new(),
            ),
        };
        crate::execution_context::restore_after_park(crate::execution_context::ParkedDispatch {
            context: self.dispatch_context,
            swaps: dispatch_swaps,
        });
        crate::coro_root::restore_root_after_park(self.root);
        crate::fault::restore_owner_after_park(self.owner);
        crate::task_scope::checked::executor::restore_polling_task_after_park(self.polling_task);
        crate::cont::restore_cleanup_scopes_after_park(self.cleanup_scopes);
        crate::restore_last_error_after_park(last_error);
        crate::actor::restore_ask_error_after_park(self.ask_error);
        crate::stream_error::restore_after_park(stream_error);
        crate::parse_error_slot::restore_after_park(parse_errors);
        SPANS.with(|slot| *slot.borrow_mut() = spans);
        crate::release_walker::restore_release_sinks_after_park(release_sinks);
        crate::actor::AdoptionHold::restore_after_park(adopting);
        crate::activation::restore_after_park(self.activations);
        TURN_CODE.set(self.turn_code);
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

/// Return address remembered for one call site that opens a [`TurnCode`] at
/// the base of a fiber turn (with a [`crate::fiber::TurnBase`]).
///
/// Each base call site keeps its own static slot instead of sharing a fixed
/// per-thread array, so adding call sites never evicts older ones and one
/// verified walk answers for every worker thread.
pub(crate) struct TurnBaseSite {
    #[cfg(unix)]
    returns_to: std::sync::atomic::AtomicUsize,
}

impl TurnBaseSite {
    pub(crate) const fn new() -> Self {
        Self {
            #[cfg(unix)]
            returns_to: std::sync::atomic::AtomicUsize::new(0),
        }
    }

    #[cfg(unix)]
    fn load(&self) -> usize {
        self.returns_to.load(std::sync::atomic::Ordering::Relaxed)
    }

    #[cfg(unix)]
    fn store(&self, returns_to: usize) {
        self.returns_to
            .store(returns_to, std::sync::atomic::Ordering::Relaxed);
    }
}

/// The innermost open [`TurnCode`] of this thread's turn.
#[derive(Clone, Copy, Default)]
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
    /// The call site's remembered base return address, when opened with a
    /// [`crate::fiber::TurnBase`]. Always `None` for nested callers so they
    /// never read or populate a base site.
    #[cfg(unix)]
    site: Option<&'static TurnBaseSite>,
}

thread_local! {
    static TURN_CODE: Cell<TurnCodeCall> = const {
        Cell::new(TurnCodeCall {
            holder: 0,
            parks_above: 0,
            #[cfg(unix)]
            site: None,
        })
    };
}

/// Open a [`TurnCode`] bound to its own static [`TurnBaseSite`] for this call
/// site. When `$base` is `Some(&TurnBase)`, the site's verified return address
/// is loaded straight into `TURN_CODE` as the turn opens; when `$base` is
/// `None`, the site is ignored and the call runs the full frame walk.
macro_rules! open_turn_code {
    ($base:expr) => {{
        static SITE: $crate::turn_poll::TurnBaseSite = $crate::turn_poll::TurnBaseSite::new();
        $crate::turn_poll::TurnCode::open_at($base, &SITE)
    }};
}
pub(crate) use open_turn_code;

/// Held by the turn machinery while it runs a turn's generated code, so that
/// a park need not walk the whole stack each time.
///
/// The function that opens it calls the generated code itself. A run of
/// generated frames that returns there therefore belongs to the innermost
/// holder: any other call from that function would have opened its own. What
/// lies beneath the holder cannot change before it returns, so one walk
/// answers for every park of the call. With a [`TurnBase`] nothing generated
/// or foreign lies beneath the holder on the fiber stack, so the call site's
/// verified return address answers immediately for every later turn on any
/// worker thread.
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
    pub(crate) fn open_at(
        base: Option<&crate::fiber::TurnBase>,
        site: &'static TurnBaseSite,
    ) -> Self {
        #[cfg(unix)]
        let (parks_above, site) = if base.is_some() {
            (site.load(), Some(site))
        } else {
            (0, None)
        };
        #[cfg(not(unix))]
        let parks_above = {
            let _ = (base, site);
            0
        };
        Self {
            outer: TURN_CODE.replace(TurnCodeCall {
                holder: stack_pointer(),
                parks_above,
                #[cfg(unix)]
                site,
            }),
            _thread_bound: std::marker::PhantomData,
        }
    }
}

impl Drop for TurnCode {
    fn drop(&mut self) {
        TURN_CODE.set(self.outer);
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
fn check_parks_above(returns_to: Option<usize>) -> bool {
    let call = TURN_CODE.get();
    if returns_to.is_some_and(|returns_to| returns_to == call.parks_above) {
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
        TURN_CODE.set(TurnCodeCall {
            parks_above,
            ..call
        });
        if let Some(site) = call.site {
            site.store(parks_above);
        }
    }
    walk.may_park
}

#[cfg(unix)]
fn only_generated_frames_above_the_turn(caller: Caller) -> bool {
    let returns_to = end_of_generated_frames(
        caller,
        stack_pointer()..crate::signal::stack::current().high,
        |pc| crate::symtab_abi::generated_at(pc.wrapping_sub(1)),
    );
    check_parks_above(returns_to)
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
    SPANS.with(|spans| {
        let Ok(spans) = spans.try_borrow() else {
            return false;
        };
        frames_may_park(generated, cfas, &spans, shift)
    })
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

thread_local! {
    /// The running turn's open [`ParkThrough`] spans, innermost last.
    static SPANS: std::cell::RefCell<Vec<Span>> = const { std::cell::RefCell::new(Vec::new()) };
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
        let depth = SPANS.with(|spans| {
            let mut spans = spans.borrow_mut();
            spans.push(Span { entry, call: 0 });
            spans.len()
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
        let previous = SPANS
            .with(|spans| std::mem::replace(&mut spans.borrow_mut()[self.depth - 1].call, address));
        let result = call();
        SPANS.with(|spans| spans.borrow_mut()[self.depth - 1].call = previous);
        result
    }
}

impl Drop for ParkThrough {
    fn drop(&mut self) {
        SPANS.with(|spans| {
            let mut spans = spans.borrow_mut();
            debug_assert_eq!(spans.len(), self.depth);
            spans.truncate(self.depth - 1);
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

    #[cfg(unix)]
    #[test]
    fn a_base_site_is_loaded_at_base_and_ignored_when_nested() {
        use super::{TurnBaseSite, TurnCode, TURN_CODE};

        static SITE: TurnBaseSite = TurnBaseSite::new();
        SITE.store(0x1234);

        // A nested caller (no TurnBase) must ignore the site and keep
        // `parks_above == 0` so it always runs the full frame walk.
        {
            let _nested = TurnCode::open_at(None, &SITE);
            let call = TURN_CODE.get();
            assert_eq!(call.parks_above, 0);
            assert!(call.site.is_none());
        }

        // A caller at the base of a fiber turn loads the verified site
        // directly when opening its TurnCode.
        let mut observed = (0usize, false);
        let _ = crate::fiber::run_turn(|base| {
            let _at_base = TurnCode::open_at(Some(base), &SITE);
            let call = TURN_CODE.get();
            observed = (call.parks_above, call.site.is_some());
        });
        assert_eq!(observed, (0x1234, true));
    }

    #[cfg(unix)]
    #[test]
    fn a_nested_caller_passing_none_refuses_to_park_across_a_foreign_frame() {
        use super::{check_parks_above, TurnBaseSite, TurnCode};

        // Even if the same call site previously proved a base return address,
        // opening with `None` ignores the remembered address and walks the
        // stack, refusing to park when non-generated frames sit beneath it.
        static SITE: TurnBaseSite = TurnBaseSite::new();
        SITE.store(0x5678);

        let mut may_park = true;
        let _ = crate::fiber::run_turn(|_base| {
            let _nested = TurnCode::open_at(None, &SITE);
            may_park = check_parks_above(Some(0x5678));
        });
        assert!(!may_park);
    }

    #[cfg(all(unix, debug_assertions))]
    #[test]
    #[should_panic(expected = "a park the full walk refuses")]
    fn a_nested_caller_wrongly_claiming_base_fails_the_walk_invariant() {
        use super::{check_parks_above, TurnBaseSite, TurnCode};

        // Counterfactual proof: if a nested caller wrongly passes `Some(base)`
        // to a site whose remembered return address matches, the fast path
        // would allow parking even though the full frame walk refuses (no
        // generated frames / foreign frame beneath). The debug invariant catches
        // and panics on that violation immediately.
        static SITE: TurnBaseSite = TurnBaseSite::new();
        SITE.store(0x9abc);

        let _ = crate::fiber::run_turn(|base| {
            let _wrongly_at_base = TurnCode::open_at(Some(base), &SITE);
            let _ = check_parks_above(Some(0x9abc));
        });
    }
}
