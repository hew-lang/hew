//! Lazy generator invocation through the shared callable and coroutine ABI.
//!
//! Polling never waits or runs a scheduler. The consumer's checked suspension
//! edges own cancellation and drain; synchronous release is legal only after
//! that drain (or before the lazy body has ever been invoked).

use crate::actor_native::lend_scopes_to_turn;
use crate::actor_native::wait_graph::{Alternatives, Waiter};
use crate::callable::HewCallableValue;
use crate::cancel_token::RetainedToken;
use crate::cont::{hew_cont_destroy, hew_cont_done, hew_cont_resume};
use crate::coro_state::{
    cancel_requested, hew_coro_state_cancel, hew_coro_state_free, hew_coro_state_new,
    hew_coro_state_resume_yield, hew_coro_state_status, hew_coro_state_token, hew_coro_state_waker,
    CoroStatus, HewCoroState,
};
use crate::execution_context::{current_context, set_current_context, HewExecutionContext};
use crate::fault::{hew_fault_drop, HewFault, HEW_FAULT_CANCELLED, HEW_FAULT_DEADLINE};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::release_walker::{HewReleaseCursor, ReleaseDriver};
use crate::util::MutexExt;
use crate::wake::{HewWaker, OwnedWaker};
use hew_cabi::value::HewValueLayout;
use std::alloc::{alloc, dealloc, handle_alloc_error, Layout};
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::AtomicUsize;
use std::sync::{Arc, Mutex};

/// Notifications retain this relay, never a generator or LLVM frame address.
/// Registering the next consumer and taking readiness use the same lock, so a
/// completion cannot be lost while a generator moves between invocation owners.
#[derive(Debug, Default)]
pub(crate) struct WakeRelay {
    inner: Mutex<(bool, Option<OwnedWaker>)>,
}

impl WakeRelay {
    pub(crate) fn observe(&self, waker: &OwnedWaker) {
        self.inner.lock_or_recover().1 = Some(waker.clone());
    }

    pub(crate) fn descriptor(this: &Arc<Self>) -> HewWaker {
        unsafe extern "C" fn wake(context: *mut c_void) {
            // A nested generator often wakes another relay. Retain and walk
            // those consumers rather than adding a native frame per generator.
            let mut next: Option<OwnedWaker> = None;
            loop {
                let context = next
                    .as_ref()
                    .map_or(context, |target| target.descriptor().context);
                // SAFETY: the caller's descriptor, or `next`, retains this relay.
                let relay = unsafe { &*context.cast::<WakeRelay>() };
                let target = {
                    let mut inner = relay.inner.lock_or_recover();
                    inner.0 = true;
                    inner.1.clone()
                };
                let Some(target) = target else { return };
                if std::ptr::fn_addr_eq(
                    target.descriptor().wake,
                    wake as unsafe extern "C" fn(*mut c_void),
                ) {
                    next = Some(target);
                } else {
                    target.wake();
                    return;
                }
            }
        }
        unsafe extern "C" fn retain(context: *mut c_void) {
            // SAFETY: the descriptor is borrowed from a live Arc allocation.
            unsafe { Arc::increment_strong_count(context.cast::<WakeRelay>()) };
        }
        unsafe extern "C" fn release(context: *mut c_void) {
            // SAFETY: consume exactly one reference acquired by retain.
            unsafe { Arc::decrement_strong_count(context.cast::<WakeRelay>()) };
        }
        HewWaker {
            context: Arc::as_ptr(this).cast_mut().cast(),
            wake,
            retain,
            release,
        }
    }
}

/// One affine generator owner. Yields and final returns reuse one aligned
/// output allocation; the published coroutine status selects its exact layout.
#[derive(Debug)]
pub struct HewCheckedGenerator {
    callable: Option<HewCallableValue>,
    invocation_slot_bytes: u64,
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    yielded: *const HewValueLayout,
    returned: *const HewValueLayout,
    allocation: Layout,
    output: *mut c_void,
    initialized: Option<*const HewValueLayout>,
    relay: Arc<WakeRelay>,
    state: *mut HewCoroState,
    frame: *mut c_void,
    fault: *mut HewFault,
    producer_fault: *mut HewFault,
    /// The fault its reader took. A later read reports it again.
    reported: Option<HewFault>,
    /// Whether the body ended after its last reader's scope had.
    cut: bool,
    closed: bool,
    release: Option<Box<ReleaseDriver>>,
    /// The actors its pending body waits on, when a selection or a `try_recv`
    /// polled it there.
    parked: Option<Vec<ActorIncarnation>>,
    /// The reader its pending body last registered its waits for, or none
    /// when a selection or a `try_recv` kept them to itself.
    registered: Option<Waiter>,
    /// The reader deadline installed on the last poll of this generator.
    polled_deadline: crate::request_deadline::RequestDeadline,
    /// The task scopes its body has open.
    open_scopes: AtomicUsize,
    /// The part of the body's poll suppression that its last reader lent it.
    lent_suppression: u32,
    /// The cancellation of the reader that started the body.
    first_reader: Option<RetainedToken>,
    _code: [crate::code_owner::CodeRoot; 4],
}

impl HewCheckedGenerator {
    unsafe fn release_owned(&mut self, parent: *mut HewCoroState, lazy: bool) -> bool {
        // SAFETY: the generator retains its output allocation and callable
        // carrier until the consuming driver completes every selected callback.
        unsafe {
            if self.release.is_none() {
                let cursor = if lazy {
                    self.callable.as_mut().map_or(ptr::null_mut(), |callable| {
                        crate::callable::hew_callable_release_begin(callable)
                    })
                } else {
                    self.initialized.take().map_or(ptr::null_mut(), |layout| {
                        HewReleaseCursor::values([(self.output, *layout)])
                    })
                };
                self.release = Some(ReleaseDriver::with_value_owner(
                    cursor,
                    self.value_owner.clone(),
                ));
            }
            let driver = self.release.as_mut().expect("generator release owner");
            if !driver.poll(parent) {
                return false;
            }
            self.fault = crate::fault::hew_fault_combine(self.fault, driver.take_fault());
            self.release = None;
            if lazy {
                if let (Some(owner), Some(callable)) = (&self.value_owner, &self.callable) {
                    owner.release_backing(
                        ptr::from_ref(callable).cast(),
                        self.invocation_slot_bytes,
                    );
                }
                self.callable = None;
            }
            true
        }
    }
}

/// Consume a nullary once callable without executing its body.
///
/// # Safety
/// The callable must have the compiler's generator body contract: yields write
/// `yielded`, completion writes `returned`, to the same output address before
/// publishing the corresponding status. Both immutable layouts outlive it.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_new(
    callable: *mut HewCallableValue,
    yielded: *const HewValueLayout,
    returned: *const HewValueLayout,
    invocation_slot_bytes: u64,
    provider_layout: *const HewValueLayout,
) -> *mut HewCheckedGenerator {
    if callable.is_null() || yielded.is_null() || returned.is_null() {
        std::process::abort();
    }
    // SAFETY: the compiler supplies both exact immutable value layouts.
    let (yield_layout, return_layout) = unsafe { (&*yielded, &*returned) };
    let allocation = Layout::from_size_align(
        yield_layout.size.max(return_layout.size).max(1),
        yield_layout.align.max(return_layout.align),
    )
    .unwrap_or_else(|_| std::process::abort());
    // SAFETY: allocation has nonzero size and valid alignment.
    let output = unsafe { alloc(allocation) };
    if output.is_null() {
        handle_alloc_error(allocation);
    }
    // SAFETY: transfer the caller's unique carrier and invalidate its old slot.
    let callable = unsafe {
        ptr::replace(
            callable,
            HewCallableValue {
                environment: ptr::null_mut(),
                descriptor: ptr::null(),
            },
        )
    };
    // SAFETY: the transferred callable and borrowed layouts are live at entry.
    // Independent roots cover producer suspension after its carrier is consumed.
    let code = unsafe {
        [
            crate::code_owner::CodeRoot::acquire((*(*callable.descriptor).environment).code_owner),
            crate::code_owner::CodeRoot::acquire(yield_layout.code_owner),
            crate::code_owner::CodeRoot::acquire(return_layout.code_owner),
            crate::code_owner::CodeRoot::acquire(
                provider_layout
                    .as_ref()
                    .map_or(ptr::null(), |layout| layout.code_owner),
            ),
        ]
    };
    Box::into_raw(Box::new(HewCheckedGenerator {
        _code: code,
        callable: Some(callable),
        invocation_slot_bytes,
        value_owner: crate::owned_value_budget::current_owner(),
        yielded,
        returned,
        allocation,
        output: output.cast(),
        initialized: None,
        relay: Arc::new(WakeRelay::default()),
        state: ptr::null_mut(),
        frame: ptr::null_mut(),
        fault: ptr::null_mut(),
        producer_fault: ptr::null_mut(),
        reported: None,
        cut: false,
        closed: false,
        release: None,
        parked: None,
        registered: None,
        polled_deadline: crate::request_deadline::RequestDeadline::default(),
        open_scopes: AtomicUsize::new(0),
        lent_suppression: 0,
        first_reader: None,
    }))
}

/// Visit the lazy callable and the generator's selected live output payload.
///
/// # Safety
/// The slot contains a live affine generator outside a concurrent poll or take.
/// Its typed descriptors and synchronous visitor remain valid throughout.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_generator(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    use crate::owned_value_budget::visit::{hew_managed_visit_callable, slot_bytes, storage};
    use hew_cabi::managed::{visit_value, DESCEND, SKIP_DESCENDANTS};
    // SAFETY: the walk retains this slot.
    if unsafe { crate::owned_value_budget::postpone(hew_managed_visit_generator, slot, visitor) } {
        return 0;
    }
    // SAFETY: the generator's affine owner excludes mutation during this walk.
    unsafe {
        let pointer = slot.cast::<*mut HewCheckedGenerator>().read();
        let Some(generator) = pointer.as_mut() else {
            return 0;
        };
        match storage(visitor, pointer.cast(), 0) {
            SKIP_DESCENDANTS => return 0,
            DESCEND => {}
            failure => return failure,
        }
        let yielded = match slot_bytes(&*generator.yielded) {
            Ok(width) => width,
            Err(failure) => return failure,
        };
        let returned = match slot_bytes(&*generator.returned) {
            Ok(width) => width,
            Err(failure) => return failure,
        };
        match storage(visitor, generator.output, yielded.max(returned)) {
            DESCEND => {
                if let Some(layout) = generator.initialized {
                    let status = visit_value(&*layout, generator.output, visitor);
                    if status != 0 {
                        return status;
                    }
                }
            }
            SKIP_DESCENDANTS => {}
            failure => return failure,
        }
        if let Some(callable) = generator.callable.as_ref() {
            match storage(
                visitor,
                ptr::from_ref(callable).cast(),
                generator.invocation_slot_bytes,
            ) {
                DESCEND => {
                    let complete = (*visitor).complete();
                    let status = hew_managed_visit_callable(
                        ptr::from_ref(callable).cast(),
                        &raw const complete,
                    );
                    if status != 0 {
                        return status;
                    }
                }
                SKIP_DESCENDANTS => {}
                failure => return failure,
            }
        }
        if let Some(driver) = &mut generator.release {
            let status = crate::release_walker::hew_managed_visit_release_driver(
                ptr::from_mut(&mut **driver).cast(),
                visitor,
            );
            if status != 0 {
                return status;
            }
        }
        let status = crate::owned_value_budget::frame::hew_managed_visit_invocation(
            generator.state,
            visitor,
        );
        if status == 0 && (*visitor).kind == hew_cabi::managed::HewManagedWalkKind::CommitTransfer {
            generator.value_owner = crate::owned_value_budget::transfer::destination_owner(visitor);
            // Its wait was registered in the turn it left. A reader that moves
            // with it, a task, would otherwise count it as registered here.
            generator.registered = None;
        }
        status
    }
}

/// Advance one ready producer or cancel and drain it during source cleanup.
/// Returns the shared `CoroStatus`; Pending requires consumer suspension.
///
/// # Safety
/// The caller exclusively borrows the live generator and retains its parent
/// invocation state through this call. A previous yield must be taken before
/// advancing, except that closing disposes it. Only this call drives the frame.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_poll(
    generator: *mut HewCheckedGenerator,
    parent: *mut HewCoroState,
    closing: bool,
) -> i32 {
    let kind = if closing { Poll::Close } else { Poll::Read };
    // SAFETY: forwarded.
    unsafe { poll(generator, parent, kind) }
}

/// What a poll of a producer is for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Poll {
    /// Its next value, for the reader that waits on it.
    Read,
    /// Its next value if it is ready, for a `try_recv` or a `select`. The body
    /// may go on waiting after this reader's scope has ended.
    Try,
    Close,
}

/// [`hew_checked_generator_poll`] for the given purpose.
///
/// # Safety
/// As [`hew_checked_generator_poll`].
#[expect(
    clippy::too_many_lines,
    reason = "one poll advances the lazy, yielded and terminal producer states"
)]
pub(crate) unsafe fn poll(
    generator: *mut HewCheckedGenerator,
    parent: *mut HewCoroState,
    kind: Poll,
) -> i32 {
    let closing = kind == Poll::Close;
    // SAFETY: the checked consumer grants exclusive access for each poll.
    let generator = unsafe { &mut *generator };
    if generator.closed {
        return CoroStatus::Complete as i32;
    }
    // SAFETY: this owner retains the invocation, which is not executing.
    let before = match unsafe { generator.state.as_ref() } {
        Some(state) => state.status(),
        None => CoroStatus::Pending as i32,
    };
    // A body that failed hands its fault to each read. One that its reader's
    // own cancellation or deadline ended is finished for later reads.
    if (before == CoroStatus::Fault as i32 || before == CoroStatus::Cancelled as i32)
        && !closing
        && generator.fault.is_null()
    {
        let Some(reported) = &generator.reported else {
            return CoroStatus::Complete as i32;
        };
        generator.fault = Box::into_raw(Box::new(reported.clone()));
        return CoroStatus::Fault as i32;
    }
    if closing && generator.state.is_null() {
        // SAFETY: the lazy environment is retained until its captures finish cleanup.
        if !unsafe { generator.release_owned(parent, true) } {
            return CoroStatus::Pending as i32;
        }
        generator.closed = true;
        return if generator.fault.is_null() {
            CoroStatus::Complete
        } else {
            CoroStatus::Fault
        } as i32;
    }
    // SAFETY: parent is retained for this call; the relay retains its waker.
    let waker = unsafe { hew_coro_state_waker(parent) };
    if waker.is_null() {
        std::process::abort();
    }
    {
        // SAFETY: parent retains the descriptor during this registration.
        let waker = unsafe { &*waker };
        let registered = &mut generator.relay.inner.lock_or_recover().1;
        if !registered.as_ref().is_some_and(|held| held.targets(waker)) {
            // SAFETY: as above.
            *registered = Some(unsafe { OwnedWaker::retain(waker) });
        }
    }
    if generator.state.is_null() {
        let descriptor = WakeRelay::descriptor(&generator.relay);
        // SAFETY: relay and parent token stay live while state retains them.
        unsafe {
            let first = RetainedToken::new(crate::coro_state::first_reader(&*parent));
            let reader = if kind == Poll::Try {
                first.unless_cancelled()
            } else {
                crate::coro_state::reader_token(&*parent)
            };
            generator.state = hew_coro_state_new(&raw const descriptor, reader);
            crate::coro_state::set_first_reader(generator.state, first.get());
            generator.first_reader = Some(first);
        }
        // SAFETY: this lazy producer exclusively initializes its invocation owner.
        unsafe {
            crate::coro_state::rebind_value_owner(
                generator.state,
                generator.value_owner.clone(),
                generator
                    .value_owner
                    .as_ref()
                    .and_then(crate::owned_value_budget::ValueOwner::execution_binding),
            );
        };
    }
    // The generator executes in its current consumer's actor turn, including
    // after ownership moves to another actor between yields.
    // SAFETY: both invocation states remain live throughout this poll.
    unsafe { crate::coro_state::rebind_consumer(generator.state, parent) };
    // The body follows the cancellation of the reader it computes for. A poll
    // that may leave the body waiting puts it back under its first reader,
    // unless that one is cancelled.
    // SAFETY: as above; a yielded frame is suspended.
    unsafe {
        if before == CoroStatus::Yielded as i32 && !closing {
            let reader = match (kind, &generator.first_reader) {
                (Poll::Try, Some(first)) => first.unless_cancelled(),
                _ => crate::coro_state::reader_token(&*parent),
            };
            crate::coro_state::follow_reader(generator.state, reader);
        }
    }
    // A deferred region that reads a generator runs to its end, and so does
    // the body that serves it. One that closes a generator cancels its body.
    // SAFETY: as above.
    unsafe {
        crate::coro_state::lend_suppression(
            generator.state,
            (!closing).then_some(&*parent),
            &mut generator.lent_suppression,
        );
    };
    // SAFETY: the active producer was just rebound to this reader.
    let rebound_deadline = unsafe { (*generator.state).execution().request_deadline };
    let deadline_changed = rebound_deadline.raw() != generator.polled_deadline.raw();
    if closing {
        // SAFETY: this owner retains the child invocation state.
        unsafe { hew_coro_state_cancel(generator.state) };
    }
    let starting = generator.callable.is_some();
    let resuming_yield = before == CoroStatus::Yielded as i32;
    if resuming_yield {
        if closing {
            // SAFETY: the output remains initialized while its children drain.
            if !unsafe { generator.release_owned(parent, false) } {
                return CoroStatus::Pending as i32;
            }
        } else if generator.initialized.is_some() {
            std::process::abort();
        }
        // SAFETY: output is uninitialized and this owner resumes exclusively.
        unsafe { hew_coro_state_resume_yield(generator.state) };
    }
    // A body that another reader left waiting, or a selection or a `try_recv`,
    // has no wait registered for this reader. It runs again to register them.
    let unregistered = before == CoroStatus::Pending as i32
        && !Alternatives::collecting()
        && !generator
            .registered
            .as_ref()
            .is_some_and(Waiter::is_current);
    let ready = std::mem::take(&mut generator.relay.inner.lock_or_recover().0);
    if starting
        || resuming_yield
        || unregistered
        || (before == CoroStatus::Pending as i32 && (ready || deadline_changed))
    {
        generator.polled_deadline = rebound_deadline;
        // SAFETY: the consumer's state is retained for this poll.
        let collecting = unsafe {
            Alternatives::collecting()
                .then(|| Alternatives::begin(parent))
                .flatten()
        };
        let previous = current_context();
        let mut context = HewExecutionContext {
            // SAFETY: child state retains its cancellation token.
            cancel_token: unsafe { hew_coro_state_token(generator.state) },
            // SAFETY: the active producer was just rebound to this reader.
            request_deadline: unsafe { (*generator.state).execution().request_deadline },
            // The retained owner changes only after transfer commits. Explicit
            // None must suppress fallback to the consumer's actor on a refused
            // transfer, while scheduling and tracing still follow that consumer.
            value_owner: &raw const generator.value_owner,
            generator_scopes: &raw const generator.open_scopes,
            prev_context: previous,
            ..HewExecutionContext::default()
        };
        // Preserve actor admission, supervisor and tracing identity while the
        // generator supplies its own cancellation and reply boundaries.
        // SAFETY: the previous context is installed for the duration of this poll.
        if let Some(parent_context) = unsafe { previous.as_ref() } {
            context.actor = parent_context.actor;
            context.actor_id = parent_context.actor_id;
            context.parent_supervisor = parent_context.parent_supervisor;
            context.supervisor_child_index = parent_context.supervisor_child_index;
            context.actor_message_type = parent_context.actor_message_type;
            context.trace = parent_context.trace;
            context.task_wait = parent_context.task_wait;
        }
        let _previous = set_current_context(&raw mut context);
        if let (Some(owner), Some(callable)) = (&generator.value_owner, &generator.callable) {
            owner.release_backing(
                ptr::from_ref(callable).cast(),
                generator.invocation_slot_bytes,
            );
        }
        if let Some(callable) = generator.callable.take() {
            generator.frame = lend_scopes_to_turn(&generator.open_scopes, || {
                // SAFETY: the compiler's once adapter owns environment cleanup on
                // every terminal path; output/state remain live until frame release.
                unsafe {
                    ((*callable.descriptor)
                        .invoke_once
                        .unwrap_or_else(|| std::process::abort()))(
                        callable.environment,
                        ptr::null(),
                        generator.output,
                        (&raw mut generator.producer_fault).cast(),
                        generator.state.cast(),
                    )
                }
            });
        } else {
            // SAFETY: Pending/Yielded frames must remain suspended and live.
            if generator.frame.is_null() || unsafe { hew_cont_done(generator.frame) } {
                std::process::abort();
            }
            lend_scopes_to_turn(&generator.open_scopes, || {
                // SAFETY: readiness and unique ownership authorize this resume.
                unsafe { hew_cont_resume(generator.frame) };
            });
        }
        let _installed = set_current_context(previous);
        let selecting = collecting.is_some();
        generator.parked = collecting.and_then(Alternatives::end);
        // SAFETY: execution returned; publication precedes this status read.
        let status = unsafe { hew_coro_state_status(generator.state) };
        if status == CoroStatus::Pending as i32 {
            generator.registered = (!selecting).then(Waiter::current);
        }
        if status == CoroStatus::Yielded as i32 {
            generator.initialized = Some(generator.yielded);
        } else if status == CoroStatus::Complete as i32 {
            generator.initialized = Some(generator.returned);
        }
    }
    // SAFETY: the frame is no longer executing.
    let status = unsafe { hew_coro_state_status(generator.state) };
    if let Some(targets) = &generator.parked {
        if status == CoroStatus::Pending as i32 && Alternatives::collecting() {
            Alternatives::park(targets.iter().copied());
        }
    }
    if status != CoroStatus::Pending as i32 && status != CoroStatus::Yielded as i32 {
        if !generator.frame.is_null() {
            // SAFETY: terminal publication must precede LLVM final suspension.
            if !unsafe { hew_cont_done(generator.frame) } {
                std::process::abort();
            }
            // SAFETY: all typed cleanup completed before final suspension.
            unsafe { hew_cont_destroy(generator.frame) };
            generator.frame = ptr::null_mut();
        }
        // Producer publication has one separate fault output while its frame
        // can still resume; an earlier abandoned-yield close fault stays owned.
        // SAFETY: the terminal producer transfers its optional fault exactly once.
        generator.fault = unsafe {
            crate::fault::hew_fault_combine(
                generator.fault,
                std::mem::take(&mut generator.producer_fault),
            )
        };
        // SAFETY: the terminal state still belongs to its last reader's scope.
        generator.cut = unsafe { cancel_requested(generator.state) };
        if closing {
            // SAFETY: terminal output remains owned through recursive cleanup.
            if !unsafe { generator.release_owned(parent, false) } {
                return CoroStatus::Pending as i32;
            }
            generator.closed = true;
            {
                // SAFETY: this close requested cancellation solely to drain.
                // Retain real producer cleanup failures, not that control marker.
                generator.fault =
                    unsafe { crate::fault::hew_fault_finish_cleanup(generator.fault) };
                return if generator.fault.is_null() {
                    CoroStatus::Complete as i32
                } else {
                    CoroStatus::Fault as i32
                };
            }
        }
    }
    status
}

/// Move the published yield into the consumer's exact destination slot.
///
/// # Safety
/// The generator must have just returned Yielded. `output` is writable storage
/// with its yield layout, currently uninitialized and disjoint from the handle.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_take(
    generator: *mut HewCheckedGenerator,
    output: *mut c_void,
) {
    // SAFETY: the consumer exclusively owns the current published yield.
    let generator = unsafe { &mut *generator };
    if generator.initialized.take() != Some(generator.yielded) {
        std::process::abort();
    }
    // SAFETY: exact size and validity are established by the checked consumer.
    unsafe {
        ptr::copy_nonoverlapping(
            generator.output.cast::<u8>(),
            output.cast::<u8>(),
            (*generator.yielded).size,
        );
    }
}

/// Transfer a terminal producer fault to its checked consumer cleanup edge. A
/// reader can handle it and read again, so the generator keeps a copy.
///
/// # Safety
/// The caller exclusively owns a terminal generator and a writable fault slot.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_take_fault(
    generator: *mut HewCheckedGenerator,
    output: *mut *mut HewFault,
) -> i32 {
    // SAFETY: move one fault obligation, leaving the producer slot empty.
    unsafe {
        let generator = &mut *generator;
        *output = std::mem::replace(&mut generator.fault, ptr::null_mut());
        let fault = (*output).as_ref();
        // The last reader's own deadline or cancellation concerns no later one.
        let cut = generator.cut
            && fault.is_some_and(|fault| {
                matches!(fault.code(), HEW_FAULT_CANCELLED | HEW_FAULT_DEADLINE)
            });
        if !generator.closed && !cut {
            generator.reported = fault.cloned();
        }
        fault.map_or(0, HewFault::code)
    }
}

/// Release storage after explicit checked cancellation and drain.
///
/// # Safety
/// This consumes the unique handle. A started producer must already be terminal;
/// invoking synchronous destruction on a pending or yielded frame is invalid.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_free(generator: *mut HewCheckedGenerator) {
    if generator.is_null() {
        return;
    }
    // SAFETY: the caller transfers the unique owning handle.
    let generator = unsafe { Box::from_raw(generator) };
    if !generator.closed
        || !generator.frame.is_null()
        || generator.callable.is_some()
        || generator.initialized.is_some()
        || generator.release.is_some()
        || !generator.producer_fault.is_null()
    {
        std::process::abort();
    }
    // SAFETY: no frame can access these uniquely owned values or invocation state.
    unsafe {
        hew_fault_drop(generator.fault);
        hew_coro_state_free(generator.state);
        if let Some(owner) = &generator.value_owner {
            let width = crate::owned_value_budget::visit::slot_bytes(&*generator.yielded)
                .and_then(|yielded| {
                    crate::owned_value_budget::visit::slot_bytes(&*generator.returned)
                        .map(|returned| yielded.max(returned))
                })
                .unwrap_or_else(|_| std::process::abort());
            owner.release_backing(generator.output, width);
            owner.release_backing(ptr::from_ref(&*generator).cast(), 0);
        }
        dealloc(generator.output.cast(), generator.allocation);
    }
}

/// Cooperatively close one borrowed generator without releasing its storage.
/// # Safety
/// The owner and parent invocation state remain live until completion; the
/// output receives the unique optional fault on a terminal result.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_generator_close_poll(
    owner: *mut c_void,
    parent: *mut c_void,
    fault: *mut *mut c_void,
) -> i32 {
    // SAFETY: the descriptor visitor selected this exact generator handle.
    unsafe {
        loop {
            let status = hew_checked_generator_poll(owner.cast(), parent.cast(), true);
            if status == CoroStatus::Yielded as i32 {
                continue;
            }
            if status == CoroStatus::Fault as i32 {
                hew_checked_generator_take_fault(owner.cast(), fault.cast());
            }
            return status;
        }
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "generator_checked_tests.rs"]
mod tests;
