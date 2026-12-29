//! The sender of a delivery and the stage its receiver has reached.

use crate::execution_context::current_context;
use crate::node_identity::HewNodeId;
use std::sync::atomic::{AtomicU8, Ordering};

/// Declaration order in `std.failure.DeliveryStage` and the wire diagnostic.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[repr(u8)]
#[serde(into = "u8", try_from = "u8")]
pub(crate) enum DeliveryStage {
    Before = 0,
    In = 1,
    After = 2,
}

impl From<DeliveryStage> for u8 {
    fn from(stage: DeliveryStage) -> Self {
        stage as Self
    }
}

impl TryFrom<u8> for DeliveryStage {
    type Error = &'static str;

    fn try_from(tag: u8) -> Result<Self, Self::Error> {
        match tag {
            0 => Ok(Self::Before),
            1 => Ok(Self::In),
            2 => Ok(Self::After),
            _ => Err("unknown delivery stage"),
        }
    }
}

/// A turn retains its stage across parks. External traps read this slot
/// without borrowing a running or concurrently retiring coroutine frame.
#[derive(Debug, Default)]
pub(crate) struct Delivery(AtomicU8);

impl Delivery {
    pub(crate) fn get(&self) -> Option<DeliveryStage> {
        DeliveryStage::try_from(self.0.load(Ordering::Acquire).checked_sub(1)?).ok()
    }

    pub(crate) fn set(&self, stage: Option<DeliveryStage>) {
        self.0.store(
            stage.map_or(0, |stage| u8::from(stage) + 1),
            Ordering::Release,
        );
    }
}

/// A fork carries its own copy so a child construction in one continuation
/// cannot mask a concurrent fault in another.
fn with_delivery<R>(f: impl FnOnce(&Delivery) -> R) -> Option<R> {
    // SAFETY: the installed context pins its task or actor for this call.
    unsafe {
        let context = current_context().as_ref()?;
        if let Some(task) = context.task_wait.as_ref() {
            return Some(f(&task.delivery));
        }
        Some(f(&context.actor.as_ref()?.native.as_ref()?.turn.delivery))
    }
}

pub(crate) fn current_stage() -> Option<DeliveryStage> {
    with_delivery(Delivery::get).flatten()
}

/// Construction runs on the spawning continuation, but its lifecycle
/// callbacks and their cleanup do not run as part of a receive handler.
pub(crate) fn enter_construction() -> Option<DeliveryStage> {
    with_delivery(|delivery| {
        let stage = delivery.get();
        delivery.set(None);
        stage
    })
    .flatten()
}

pub(crate) fn restore_stage(stage: DeliveryStage) {
    with_delivery(|delivery| delivery.set(Some(stage)));
}

/// Mark a generated receive boundary in the current turn. The tags are
/// `BeforeHandler` (0), `InHandler` (1) and `AfterHandler` (2).
#[no_mangle]
pub extern "C" fn hew_call_set_stage(stage: u32) {
    let Some(stage) = u8::try_from(stage)
        .ok()
        .and_then(|tag| DeliveryStage::try_from(tag).ok())
    else {
        std::process::abort();
    };
    restore_stage(stage);
}

/// Plain identity carried from mailbox admission through a complete actor turn.
#[repr(C)]
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct HewCallerStamp {
    /// Task = 0, actor = 1, timer = 2, authenticated peer = 3.
    pub kind: u64,
    /// Peer identity, or the actor's serial in `lo` when `kind` is 1.
    pub identity: HewNodeId,
}

impl HewCallerStamp {
    pub(crate) fn actor(actor_id: u64) -> Self {
        Self {
            kind: 1,
            identity: HewNodeId {
                hi: 0,
                lo: crate::pid::hew_pid_serial(actor_id),
            },
        }
    }

    pub(crate) const fn timer() -> Self {
        Self {
            kind: 2,
            identity: HewNodeId { hi: 0, lo: 0 },
        }
    }

    pub(crate) const fn is_timer(self) -> bool {
        self.kind == 2
    }

    /// The serial of the sending actor, when an actor sent.
    pub(crate) const fn actor_serial(self) -> Option<u64> {
        if self.kind == 1 {
            Some(self.identity.lo)
        } else {
            None
        }
    }

    #[cfg(any(test, not(target_arch = "wasm32")))]
    pub(crate) const fn peer(identity: HewNodeId) -> Self {
        Self { kind: 3, identity }
    }
}

/// Snapshot the local sender, independently of who called its current handler.
pub(crate) fn local_sender() -> HewCallerStamp {
    let context = current_context();
    // SAFETY: a non-null TLS context lives throughout the current execution.
    let Some(context) = (unsafe { context.as_ref() }) else {
        return HewCallerStamp::default();
    };
    if context.actor_id == 0 {
        HewCallerStamp::default()
    } else {
        HewCallerStamp::actor(context.actor_id)
    }
}

/// Borrowed only through synchronous admission setup. A mailbox retains
/// the stamp and its own reference to the immutable metadata.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewSender {
    pub(crate) stamp: HewCallerStamp,
    pub(crate) metadata: *const crate::bytes::BytesTriple,
}

impl HewSender {
    pub(crate) fn local() -> Self {
        Self {
            stamp: local_sender(),
            metadata: std::ptr::null(),
        }
    }
}

/// Snapshot the author of a checked call, including helper calls during construction.
/// # Safety
/// `state` is null or a live checked invocation. `out` is writable for one sender.
/// `metadata` is null or a lexical snapshot live through admission setup.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_state_sender(
    state: *const crate::coro_state::HewCoroState,
    metadata: *const crate::bytes::BytesTriple,
    out: *mut HewSender,
) {
    // A synchronous stream constructor can run without a coroutine frame.
    // SAFETY: the caller retains a non-null invocation throughout this snapshot.
    let Some(state) = (unsafe { state.as_ref() }) else {
        // SAFETY: the compiler lends space for one sender.
        unsafe {
            out.write(HewSender {
                stamp: local_sender(),
                metadata,
            });
        }
        return;
    };
    let id = state.execution().actor_turn.actor_id();
    let caller = if id == 0 {
        HewCallerStamp::default()
    } else {
        HewCallerStamp::actor(id)
    };
    // SAFETY: the caller supplies the complete output slot.
    unsafe {
        out.write(HewSender {
            stamp: caller,
            metadata,
        });
    }
}

/// Snapshot an unstructured host ingress sender through its existing runtime authority.
/// # Safety
/// `out` is writable for one sender.
#[no_mangle]
pub unsafe extern "C" fn hew_local_sender(out: *mut HewSender) {
    // SAFETY: the caller supplies the complete output slot.
    unsafe { out.write(HewSender::local()) };
}

/// Read the delivery identity of the current actor turn.
///
/// # Safety
/// `out` must be null or writable for one caller stamp.
#[no_mangle]
pub unsafe extern "C" fn hew_call_caller(out: *mut HewCallerStamp) {
    if out.is_null() {
        return;
    }
    let context = current_context();
    // SAFETY: a non-null TLS context lives throughout the current execution.
    let caller =
        unsafe { context.as_ref() }.map_or(HewCallerStamp::default(), |context| context.caller);
    // SAFETY: the caller supplies a writable output slot.
    unsafe { out.write(caller) };
}

/// Record why the current delivery is refused: trace it, and keep the reason
/// with the reply or stream that will report it. The reason stays unread until
/// the turn ends in that refusal. A one-way delivery has no caller to tell, so
/// it logs a warning.
///
/// # Safety
/// `handler` and `reason` are null or live managed strings borrowed by the call.
#[no_mangle]
pub unsafe extern "C" fn hew_call_refusal_log(
    message: u32,
    handler: *const hew_cabi::string::HewString,
    reason: *const hew_cabi::string::HewString,
) {
    let context = current_context();
    // SAFETY: a non-null TLS context remains live for this activation.
    let Some(context) = (unsafe { context.as_ref() }) else {
        return;
    };
    // SAFETY: both managed strings are borrowed for this runtime call.
    let (handler, reason) = unsafe {
        (
            hew_cabi::string::string_as_str(handler),
            hew_cabi::string::string_as_str(reason),
        )
    };
    crate::tracing::record_delivery_refused(context, message.cast_signed(), reason);
    let refusal = std::sync::Arc::new(crate::failure_snapshot::FailureSnapshot::refusal(reason));
    // SAFETY: the intercepting turn owns the activation. Its actor retains
    // the checked invocation until the dispatcher finishes this turn.
    let streamed = unsafe {
        context
            .actor
            .as_ref()
            .and_then(|actor| {
                actor
                    .checked_invocation
                    .load(Ordering::Acquire)
                    .cast::<crate::coro_state::HewCoroState>()
                    .as_ref()
            })
            .and_then(|state| state.execution().actor_stream())
            .map(|stream| stream.core.set_actor_stream_refusal(refusal.clone()))
            .is_some()
    };
    if !context.reply_channel.is_null() {
        // SAFETY: the turn holds the sender reference until it publishes.
        unsafe {
            crate::reply_channel::set_refusal(context.reply_channel.cast(), refusal);
        }
    } else if !streamed {
        crate::log_core::runtime_warning(&format!(
            "actor.delivery_refused actor={} handler={handler} reason={reason:?}",
            crate::pid::hew_pid_serial(context.actor_id)
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};

    /// A worker may drain several deliveries in a single activation. The
    /// second dispatch must not inherit the first handler's stage.
    #[test]
    fn delivery_stage_ends_between_messages_in_one_activation() {
        unsafe extern "C-unwind" fn dispatch(
            _context: *mut HewExecutionContext,
            state: *mut std::ffi::c_void,
            _message: i32,
            _data: *mut std::ffi::c_void,
            _size: usize,
            _borrow_mode: i32,
        ) -> *mut std::ffi::c_void {
            // SAFETY: the fixture owns the vector for both dispatches.
            let seen = unsafe { &mut *state.cast::<Vec<Option<DeliveryStage>>>() };
            seen.push(current_stage());
            hew_call_set_stage(2);
            std::ptr::null_mut()
        }

        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut seen = Vec::<Option<DeliveryStage>>::new();
        let mut actor = crate::test_actor::stub_actor();
        actor.native = Some(crate::actor_native::NativeActor::default());
        actor.dispatch = Some(dispatch);
        actor.state = (&raw mut seen).cast();
        actor.state_size = size_of_val(&seen);
        // SAFETY: one synchronous activation owns both messages and the state.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            actor.mailbox = mailbox.cast();
            for id in [1, 2] {
                assert_eq!(
                    crate::mailbox::hew_mailbox_send(mailbox, id, std::ptr::null_mut(), 0),
                    0
                );
            }
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        assert_eq!(seen, [None, None]);
    }

    #[test]
    fn primary_fault_retains_stage_before_cleanup_and_construction() {
        let _guard = crate::runtime_test_guard();
        let mut actor = crate::test_actor::stub_actor();
        actor.native = Some(crate::actor_native::NativeActor::default());
        let _context = TestExecutionContext::install(HewExecutionContext {
            actor: &raw mut actor,
            ..HewExecutionContext::default()
        });
        let mut child = std::mem::MaybeUninit::uninit();
        hew_call_set_stage(1);
        // SAFETY: the invocation and nested storage belong to this test. No
        // generated code is running and both snapshots have live sources.
        unsafe {
            let parent = crate::actor_native::hew_actor_coro_state_new();
            let mut failure = crate::fault::HewFault::with_message(212, "handler".into());
            crate::coro_state::hew_coro_state_init_construction(child.as_mut_ptr(), parent);
            let lifecycle = crate::fault::HewFault::with_message(212, "start".into());
            let mut rethrown = lifecycle.clone();
            assert_eq!(lifecycle.snapshot().unwrap().stage, None);
            crate::coro_state::hew_coro_state_free(child.as_mut_ptr());
            crate::fault::hew_fault_rethrow_construction(&raw mut rethrown);
            assert_eq!(current_stage(), Some(DeliveryStage::In));
            hew_call_set_stage(2);
            assert_eq!(lifecycle.snapshot().unwrap().stage, None);
            assert_eq!(rethrown.snapshot().unwrap().stage, Some(DeliveryStage::In));
            failure.append(rethrown);
            assert_eq!(failure.snapshot().unwrap().stage, Some(DeliveryStage::In));
            crate::actor_native::hew_actor_coro_finish(parent, std::ptr::null_mut());
        }
    }

    #[test]
    fn trap_bridge_retains_the_stage_before_unwind() {
        let _guard = crate::runtime_test_guard();
        let mut actor = crate::test_actor::stub_actor();
        actor.native = Some(crate::actor_native::NativeActor::default());
        let _context = TestExecutionContext::install(HewExecutionContext {
            actor: &raw mut actor,
            flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
            ..HewExecutionContext::default()
        });
        let unwind = std::panic::catch_unwind(|| {
            hew_call_set_stage(0);
            // SAFETY: the installed actor context is enclosed by this catch.
            unsafe { crate::supervisor::hew_trap_with_code(202) };
        });
        assert!(unwind.is_err());
        hew_call_set_stage(1);
        let failure = actor.native.as_ref().unwrap().fault_snapshot().unwrap();
        assert_eq!(failure.stage, Some(DeliveryStage::Before));
        assert!(crate::fault::take_crash_cause(202).is_some());
    }

    #[test]
    fn outgoing_calls_use_the_sending_actor_not_its_incoming_peer() {
        let peer = HewCallerStamp::peer(HewNodeId { hi: 17, lo: 23 });
        let _context = TestExecutionContext::install(HewExecutionContext {
            actor_id: 91,
            caller: peer,
            ..HewExecutionContext::default()
        });
        let mut incoming = HewCallerStamp::default();
        // SAFETY: incoming is a writable output slot for this call.
        unsafe { hew_call_caller(&raw mut incoming) };
        assert_eq!(incoming, peer);
        assert_eq!(local_sender(), HewCallerStamp::actor(91));
    }

    /// A running node packs its route slot over the serial; a program's
    /// `ActorId` is the serial alone, as `DownTarget.Local` is.
    #[test]
    fn an_actors_stamp_is_its_serial_on_every_route() {
        let stamp = HewCallerStamp::actor(crate::pid::hew_pid_make(3, 91));
        assert_eq!(stamp, HewCallerStamp::actor(91));
        assert_eq!(stamp.identity.lo, 91);
        let target = crate::monitor::HewNotificationTarget::local(crate::pid::hew_pid_make(3, 91));
        assert_eq!(target.slot, stamp.identity.lo);
    }
}
