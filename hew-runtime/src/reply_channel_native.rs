//! Non-blocking reply observation for checked native invocations.

#[cfg(test)]
use super::hew_reply_channel_new;
use super::{
    hew_reply_channel_failure_kind, hew_reply_channel_free, hew_reply_channel_is_orphaned,
    hew_reply_channel_is_ready, hew_reply_channel_retain, hew_reply_payload_free, take_ready_reply,
    HewReplyChannel, HewReplyDropFn,
};
use crate::internal::types::{AskError, HEW_REPLY_FAIL_HANDLER_TRAPPED, HEW_REPLY_FAIL_NONE};
use crate::release_walker::HewReleaseCursor;
use crate::util::MutexExt;
use crate::wake::{HewWaker, OwnedWaker};
use hew_cabi::value::HewValueReleaseStart;
use std::{ffi::c_void, ptr, sync::atomic::Ordering};

#[path = "reply_channel_native_operation.rs"]
mod operation;
pub use operation::{
    hew_actor_reply_free_native, hew_actor_reply_poll_native, hew_actor_reply_start_native,
    hew_actor_reply_take_cleanup_native, HewNativeReply,
};

#[derive(Default)]
pub(super) struct NativeReplyOwner {
    pub(super) waker: Option<OwnedWaker>,
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    payload_owned: bool,
    binding: Option<crate::owned_value_budget::transfer::DestinationBinding>,
    gate: Option<usize>,
    // The ordinary reply retains only its publisher. Keep that registration
    // inline; competing ownership transfers can spill without changing the gate.
    waiters: smallvec::SmallVec<[(usize, OwnedWaker); 1]>,
}

impl NativeReplyOwner {
    fn claim(&mut self, identity: usize, waker: Option<OwnedWaker>) -> bool {
        if !self.waiters.iter().any(|(id, _)| *id == identity) {
            if let Some(waker) = waker {
                self.waiters.push((identity, waker));
            }
        }
        if self.gate.is_some_and(|owner| owner != identity) {
            return false;
        }
        self.gate = Some(identity);
        true
    }
}

unsafe fn release_gate(channel: *const HewReplyChannel, identity: usize) {
    // SAFETY: every gate owner retains its receiving or sending channel reference.
    let wakes = unsafe {
        let mut owner = (*channel).native.lock_or_recover();
        owner.waiters.retain(|(id, _)| *id != identity);
        if owner.gate != Some(identity) {
            return;
        }
        owner.gate = None;
        std::mem::take(&mut owner.waiters)
    };
    for (_, wake) in wakes {
        wake.wake();
    }
}

pub(super) unsafe fn wake_publishers(channel: *const HewReplyChannel) {
    // SAFETY: the cancelling owner retains this channel through notification.
    let wakes = unsafe {
        (*channel)
            .native
            .lock_or_recover()
            .waiters
            .iter()
            .map(|(_, wake)| wake.clone())
            .collect::<Vec<_>>()
    };
    for wake in wakes {
        wake.wake();
    }
}

/// Inspect only an actually deposited typed reply, never its expected width.
/// # Safety
/// The receiving operation retains the channel and excludes concurrent takes.
pub(crate) unsafe fn visit_managed_reply(
    channel: *const HewReplyChannel,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    use crate::owned_value_budget::transfer::{
        destination_binding, destination_owner, transfer_identity, transfer_waker,
    };
    use crate::owned_value_budget::visit::{slot_bytes, storage};
    use hew_cabi::managed::{
        visit_value, HewManagedWalkKind, DESCEND, SKIP_DESCENDANTS, TRANSFER_PENDING, UNDESCRIBED,
    };
    // SAFETY: the receiving owner retains the channel through this synchronous walk.
    unsafe {
        let Some(channel) = channel.as_ref() else {
            return 0;
        };
        let kind = (*visitor).kind;
        let transfer = matches!(
            kind,
            HewManagedWalkKind::PrepareTransfer
                | HewManagedWalkKind::CommitTransfer
                | HewManagedWalkKind::ResumeTransfer
                | HewManagedWalkKind::AbortTransfer
        );
        let identity = if transfer {
            transfer_identity(visitor) as usize
        } else {
            0
        };
        let mut owner = channel.native.lock_or_recover();
        if kind == HewManagedWalkKind::PrepareTransfer
            && !owner.claim(identity, transfer_waker(visitor))
        {
            return TRANSFER_PENDING;
        }
        if kind == HewManagedWalkKind::AbortTransfer && owner.gate != Some(identity) {
            drop(owner);
            release_gate(channel, identity);
            return 0;
        }
        if kind == HewManagedWalkKind::CommitTransfer {
            owner.value_owner = destination_owner(visitor);
            owner.binding = destination_binding(visitor);
        }
        // A transfer gate pins publication across this entire graph walk.
        // Ordinary account visits occur before admission or after a frozen walk.
        let status = if channel.ready.load(Ordering::Acquire) && !channel.value.is_null() {
            match channel.native_layout.as_ref() {
                Some(layout) => match slot_bytes(layout) {
                    Ok(bytes) => match storage(visitor, channel.value, bytes) {
                        DESCEND => visit_value(layout, channel.value, visitor),
                        SKIP_DESCENDANTS => 0,
                        failure => failure,
                    },
                    Err(failure) => failure,
                },
                None => UNDESCRIBED,
            }
        } else {
            0
        };
        drop(owner);
        if matches!(
            kind,
            HewManagedWalkKind::ResumeTransfer | HewManagedWalkKind::AbortTransfer
        ) {
            release_gate(channel, identity);
        }
        status
    }
}

pub(super) unsafe fn drop_reply_value(channel: *mut HewReplyChannel, value: *mut c_void) {
    // SAFETY: final channel destruction owns the published value exclusively.
    unsafe {
        let owner = {
            let mut native = (*channel).native.lock_or_recover();
            std::mem::take(&mut native.payload_owned).then(|| native.value_owner.clone())
        };
        match owner {
            Some(owner) => {
                crate::owned_value_budget::with_value_owner(&owner, || {
                    super::run_registered_reply_drop_on_value(channel, value);
                });
                if let Some(owner) = owner {
                    let width =
                        crate::owned_value_budget::visit::slot_bytes(&*(*channel).native_layout)
                            .unwrap_or_else(|_| std::process::abort());
                    owner.release_backing(value, width);
                }
            }
            None => super::run_registered_reply_drop_on_value(channel, value),
        }
    }
}

/// Create a receiver reference and register its retained readiness target and
/// typed reply destructor before any sender can publish a result.
///
/// # Safety
/// `waker` is a live descriptor. `drop_reply` destroys exactly the embedded
/// resources of the reply type, without freeing the supplied wrapper.
#[no_mangle]
pub unsafe extern "C" fn hew_reply_channel_new_native(
    waker: *const HewWaker,
    drop_reply: Option<HewReplyDropFn>,
    reply_release: Option<HewValueReleaseStart>,
    layout: *const hew_cabi::value::HewValueLayout,
) -> *mut HewReplyChannel {
    if waker.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the descriptor and optional layout are live for construction.
    unsafe {
        let native_owner = NativeReplyOwner {
            waker: Some(OwnedWaker::retain(&*waker)),
            value_owner: crate::owned_value_budget::current_owner(),
            payload_owned: false,
            binding: crate::owned_value_budget::transfer::current_binding(),
            gate: None,
            waiters: smallvec::SmallVec::new(),
        };
        let native_reply_release = layout
            .as_ref()
            .map_or(reply_release, |layout| layout.release_start);
        let native_code = layout
            .as_ref()
            .map(|layout| crate::code_owner::CodeRoot::acquire(layout.code_owner));
        super::new_native_channel(
            native_owner,
            drop_reply,
            native_reply_release,
            layout,
            native_code,
        )
    }
}

/// Poll once without blocking. Returns -1 while pending or a runtime `AskError`
/// tag (zero transfers the reply into `output`).
/// Failure leaves any deposited value with the channel's typed destructor.
///
/// # Safety
/// `channel` is the unique live receiver reference. `output` has `expected_size`
/// writable bytes. After a terminal result, release the channel without polling
/// again. The expected size and destructor describe the same reply type.
#[no_mangle]
pub unsafe extern "C" fn hew_reply_channel_poll_native(
    channel: *mut HewReplyChannel,
    expected_size: usize,
    output: *mut c_void,
) -> i32 {
    if channel.is_null() || (expected_size != 0 && output.is_null()) {
        return AskError::SendFailed as i32;
    }
    // SAFETY: observing shares the same unique receiver and expected layout.
    let status = unsafe { hew_reply_channel_status_native(channel, expected_size) };
    if status != AskError::None as i32 {
        return status;
    }
    // SAFETY: readiness published the matching payload; this is the only take.
    unsafe {
        if (*channel).value_is_inline {
            (*channel).value_is_inline = false;
            if expected_size != 0 {
                ptr::copy_nonoverlapping(
                    (*channel).inline_value.as_ptr(),
                    output.cast::<u8>(),
                    expected_size,
                );
            }
            return AskError::None as i32;
        }
        let value = take_ready_reply(channel, None);
        if expected_size != 0 {
            ptr::copy_nonoverlapping(value.cast::<u8>(), output.cast::<u8>(), expected_size);
        }
        if (*channel).payload_owned.swap(false, Ordering::AcqRel) {
            let owner = {
                let mut native = (*channel).native.lock_or_recover();
                std::mem::take(&mut native.payload_owned).then(|| native.value_owner.clone())
            };
            if let Some(Some(owner)) = owner.filter(|_| !value.is_null()) {
                let width =
                    crate::owned_value_budget::visit::slot_bytes(&*(*channel).native_layout)
                        .unwrap_or_else(|_| std::process::abort());
                owner.release_backing(value, width);
            }
        }
        hew_reply_payload_free(value.cast(), expected_size);
    }
    AskError::None as i32
}

/// Observe completion without taking a reply or its embedded resources.
/// Repeated observations return the same result until the receiver takes it.
///
/// # Safety
/// `channel` is a live receiver, with no concurrent consuming observer.
#[no_mangle]
pub unsafe extern "C" fn hew_reply_channel_status_native(
    channel: *mut HewReplyChannel,
    expected_size: usize,
) -> i32 {
    if channel.is_null() {
        return AskError::SendFailed as i32;
    }
    // SAFETY: the caller owns the receiver reference. The ready acquire publishes
    // the sender's payload and classification before either is inspected.
    unsafe {
        let failure = hew_reply_channel_failure_kind(channel);
        let terminal = match failure {
            crate::internal::types::HEW_REPLY_FAIL_TIMEOUT => Some(AskError::Timeout),
            crate::internal::types::HEW_REPLY_FAIL_UNAUTHORIZED => Some(AskError::Unauthorized),
            crate::internal::types::HEW_REPLY_FAIL_STALE_REF => Some(AskError::StaleRef),
            crate::internal::types::HEW_REPLY_FAIL_CONNECTION_DROPPED => {
                Some(AskError::ConnectionDropped)
            }
            crate::internal::types::HEW_REPLY_FAIL_LOCAL_SHUTDOWN => Some(AskError::LocalShutdown),
            _ => None,
        };
        if let Some(terminal) = terminal {
            return terminal as i32;
        }
        if !hew_reply_channel_is_ready(channel) {
            return -1;
        }
        if hew_reply_channel_is_orphaned(channel) != 0 {
            return AskError::OrphanedAsk as i32;
        }
        if (*channel).cancelled.load(Ordering::Acquire) {
            return AskError::Cancelled as i32;
        }
        let failure = hew_reply_channel_failure_kind(channel);
        if failure == crate::internal::types::HEW_REPLY_FAIL_REFUSED {
            return AskError::Refused as i32;
        }
        if failure == HEW_REPLY_FAIL_HANDLER_TRAPPED {
            return AskError::HandlerTrapped as i32;
        }
        if failure != HEW_REPLY_FAIL_NONE {
            return AskError::SendFailed as i32;
        }
        if (*channel).value_size != expected_size
            || (expected_size != 0 && (*channel).value.is_null() && !(*channel).value_is_inline)
        {
            return AskError::PayloadSizeMismatch as i32;
        }
        AskError::None as i32
    }
}

/// Settle expiry against reply publication using the reply owner's lock.
/// A published reply wins even when its observer resumes after the deadline.
/// # Safety
/// The optional channel remains retained through this call.
pub(crate) unsafe fn expire_native_request(channel: *mut HewReplyChannel) {
    // SAFETY: the caller retains this optional reply owner.
    unsafe { fail_native_request(channel, crate::internal::types::HEW_REPLY_FAIL_TIMEOUT) };
}

/// Refuse a queued remote request through its existing terminal reply owner.
///
/// # Safety
/// The scheduler retains this channel through the refusal.
pub(crate) unsafe fn reject_remote_request(channel: *mut HewReplyChannel, reason: AskError) {
    let failure = match reason {
        AskError::StaleRef => crate::internal::types::HEW_REPLY_FAIL_STALE_REF,
        AskError::ConnectionDropped => crate::internal::types::HEW_REPLY_FAIL_CONNECTION_DROPPED,
        AskError::LocalShutdown => crate::internal::types::HEW_REPLY_FAIL_LOCAL_SHUTDOWN,
        _ => crate::internal::types::HEW_REPLY_FAIL_UNAUTHORIZED,
    };
    // SAFETY: this retained reply owner settles the queued request.
    unsafe { fail_native_request(channel, failure) };
}

unsafe fn fail_native_request(channel: *mut HewReplyChannel, failure: i32) {
    // SAFETY: the caller retains the optional reply owner.
    let Some(channel_ref) = (unsafe { channel.as_ref() }) else {
        return;
    };
    let mut guard = channel_ref.native.lock_or_recover();
    if channel_ref.ready.load(Ordering::Acquire)
        || channel_ref.fail_reason.load(Ordering::Acquire) != HEW_REPLY_FAIL_NONE
    {
        return;
    }
    if channel_ref
        .fail_reason
        .compare_exchange(
            HEW_REPLY_FAIL_NONE,
            failure,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_err()
    {
        return;
    }
    // SAFETY: this retained channel is still awaiting terminal publication.
    unsafe { super::withdraw_native_request(channel) };
    channel_ref.cancelled.store(true, Ordering::Release);
    let waker = guard.waker.take();
    drop(guard);
    // SAFETY: the caller retains the channel while this publication completes and wakes its registrations.
    unsafe { wake_publishers(channel) };
    if let Some(waker) = waker {
        waker.wake();
    }
}

/// Submit an ask payload and retain its reply sender reference on admission.
/// This consumes the payload on every outcome, returning a runtime `AskError` tag.
///
/// # Safety
/// `payload` is a malloc wrapper whose initialized fields belong to this call.
/// `drop_payload` releases those fields without freeing the wrapper. `channel` is a live
/// receiver reference with its wake target and reply destructor already set.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_actor_ask_submit_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    channel: *mut HewReplyChannel,
) -> i32 {
    // SAFETY: this call owns the complete payload, including every failure leg.
    unsafe {
        if channel.is_null() {
            if !payload.is_null() {
                drop_payload(payload);
                crate::mem::buf_free(payload);
            }
            return AskError::SendFailed as i32;
        }
        if size > 0 && payload.is_null() {
            return AskError::SendFailed as i32;
        }
        let envelope = crate::mailbox::hew_msg_envelope_new(payload, size, Some(drop_payload));
        if envelope.is_null() {
            if !payload.is_null() {
                drop_payload(payload);
                crate::mem::buf_free(payload);
            }
            return AskError::SendFailed as i32;
        }
        hew_reply_channel_retain(channel);
        let outcome = crate::actor::try_submit_native_request(
            token,
            message,
            envelope,
            channel.cast(),
            true,
            crate::actor_caller::local_sender(),
            None,
        );
        let error = match outcome {
            crate::mailbox::SendOutcome::Enqueued => return AskError::None as i32,
            crate::mailbox::SendOutcome::Failed => AskError::MailboxFull,
            crate::mailbox::SendOutcome::Closed => {
                if crate::supervisor::actor_role_is_restarting(token) {
                    AskError::ActorRestarting
                } else {
                    AskError::ActorStopped
                }
            }
            crate::mailbox::SendOutcome::ShuttingDown => AskError::LocalShutdown,
            crate::mailbox::SendOutcome::Oom => AskError::SendFailed,
            _ => unreachable!("native admission does not apply implicit overflow policies"),
        };
        crate::mailbox::hew_msg_envelope_release(envelope);
        hew_reply_channel_free(channel);
        error as i32
    }
}

/// Cancel observation and detach an already deposited reply for consuming cleanup.
/// Publication and detachment use one lock, so late replies stay with their producer.
/// # Safety
/// The channel is null or retained by its unique receiving operation.
pub(crate) unsafe fn cancel_take_release(channel: *mut HewReplyChannel) -> *mut HewReleaseCursor {
    if channel.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the operation retains the receiving reference through detachment.
    unsafe {
        let mut guard = (*channel).native.lock_or_recover();
        (*channel).cancelled.store(true, Ordering::Release);
        let waker = guard.waker.take();
        (*channel).value_is_inline = false;
        let value = std::mem::replace(&mut (*channel).value, ptr::null_mut());
        let size = (*channel).value_size;
        let start = (*channel).native_reply_release;
        let value_owner =
            std::mem::take(&mut guard.payload_owned).then(|| guard.value_owner.clone());
        drop(guard);
        drop(waker);
        wake_publishers(channel);
        if value.is_null() {
            return ptr::null_mut();
        }
        if let Some(owner) = value_owner {
            return operation::release_payload(
                value,
                &*(*channel).native_layout,
                owner,
                (*channel).native_code.as_ref().unwrap().clone(),
            );
        }
        if let Some(start) = start {
            let cursor = HewReleaseCursor::payload(value, size, start, true);
            if let Some(code) = &(*channel).native_code {
                HewReleaseCursor::after(
                    cursor,
                    crate::release_walker::ReleaseItem::CodeRoot(code.clone()),
                );
            }
            cursor
        } else {
            super::run_registered_reply_drop_on_value(channel, value);
            crate::mem::buf_free(value);
            ptr::null_mut()
        }
    }
}

/// Transfer a completed reply or return its undelivered owners for cleanup.
/// # Safety
/// The result slot remains live until the returned cursor is fully consumed.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_actor_reply_native(
    value: *mut c_void,
    size: usize,
    drop_reply: Option<HewReplyDropFn>,
    reply_release: Option<HewValueReleaseStart>,
) -> *mut HewReleaseCursor {
    let channel = crate::execution_context::hew_get_reply_channel().cast::<HewReplyChannel>();
    let mut delivered = false;
    // SAFETY: this activation owns the sender reference and the live result slot.
    unsafe {
        if !channel.is_null() {
            crate::execution_context::mark_current_reply_channel_consumed(channel.cast());
            let mut guard = (*channel).native.lock_or_recover();
            if !(*channel).cancelled.load(Ordering::Acquire) {
                let can_inline = size > 0
                    && size <= 16
                    && !value.is_null()
                    && drop_reply.is_none()
                    && reply_release.is_none()
                    && (*channel).native_reply_release.is_none()
                    && (*channel).native_layout.as_ref().is_none_or(|layout| {
                        layout.ownership_kind == hew_cabi::value::HewTypeOwnershipKind::Plain
                            && layout.drop_fn.is_none()
                            && layout.release_start.is_none()
                    });
                if can_inline {
                    ptr::copy_nonoverlapping(
                        value.cast::<u8>(),
                        (*channel).inline_value.as_mut_ptr(),
                        size,
                    );
                    (*channel).value = ptr::null_mut();
                    (*channel).value_is_inline = true;
                    (*channel).value_size = size;
                    delivered = true;
                } else {
                    let copied = if size == 0 {
                        ptr::null_mut()
                    } else if value.is_null() {
                        super::hew_reply_channel_mark_allocation_failed(channel);
                        ptr::null_mut()
                    } else {
                        super::alloc_reply_buffer(size)
                    };
                    if size == 0 || !copied.is_null() {
                        if size != 0 {
                            ptr::copy_nonoverlapping(value.cast::<u8>(), copied.cast::<u8>(), size);
                        }
                        (*channel).value = copied;
                        (*channel).value_size = size;
                        delivered = true;
                    } else if !value.is_null() {
                        super::hew_reply_channel_mark_allocation_failed(channel);
                    }
                }
                (*channel).ready.store(true, Ordering::Release);
            }
            let waker = guard.waker.take();
            drop(guard);
            if let Some(waker) = waker {
                waker.wake();
            }
            super::hew_reply_channel_free(channel);
        }
        if delivered {
            ptr::null_mut()
        } else if let Some(start) = reply_release {
            HewReleaseCursor::payload(value, size, start, false)
        } else {
            if let Some(drop) = drop_reply {
                drop(value);
            }
            ptr::null_mut()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::execution_context::TestExecutionContext;
    use crate::reply_channel::{
        hew_reply, hew_reply_channel_cancel, hew_reply_channel_publish_crash_fallback,
        hew_reply_channel_retire_orphaned_ask_sender_ref,
    };
    use crate::wake::blocking::Readiness;
    use crate::HewExecutionContext;
    use std::sync::atomic::AtomicUsize;
    use std::sync::Arc;

    #[test]
    fn reply_gate_keeps_one_waiter_inline_and_wakes_spilled_waiters() {
        let _runtime = crate::runtime_test_guard();
        let (first_ready, first) = Readiness::new();
        let (second_ready, second) = Readiness::new();
        let channel = hew_reply_channel_new();
        // SAFETY: this fixture retains the channel through every gate operation.
        unsafe {
            {
                let mut owner = (*channel).native.lock_or_recover();
                assert!(owner.claim(1, Some(first.clone())));
                assert!(owner.claim(1, Some(first.clone())));
                assert_eq!(owner.waiters.len(), 1, "repeated polls reuse registration");
                assert!(
                    !owner.waiters.spilled(),
                    "one publisher needs no allocation"
                );
                assert!(!owner.claim(2, Some(second.clone())));
                assert!(owner.waiters.spilled());
            }
            // Cancellation must still reach the gate holder and its competitor.
            wake_publishers(channel);
            assert!(first_ready.take_ready());
            assert!(second_ready.take_ready());
            release_gate(channel, 1);
            assert!(!first_ready.take_ready());
            assert!(second_ready.take_ready());
            {
                let mut owner = (*channel).native.lock_or_recover();
                assert!(owner.gate.is_none());
                assert!(owner.waiters.is_empty());
                assert!(owner.claim(2, Some(second.clone())));
                assert!(!owner.waiters.spilled());
            }
            release_gate(channel, 2);
            hew_reply_channel_free(channel);
        }
        assert_eq!(Arc::strong_count(&first_ready), 2);
        assert_eq!(Arc::strong_count(&second_ready), 2);
    }

    #[repr(C)]
    struct Reply(*mut Arc<AtomicUsize>);

    fn reply(drops: &Arc<AtomicUsize>) -> Reply {
        Reply(Box::into_raw(Box::new(drops.clone())))
    }

    unsafe extern "C" fn drop_reply(value: *mut c_void) {
        // SAFETY: each initialized reply transfers its one Box exactly once.
        unsafe {
            let value = &mut *value.cast::<Reply>();
            let count = Box::from_raw(value.0);
            value.0 = ptr::null_mut();
            count.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn native_ask_reply_wakes_after_creator_release_and_transfers_owned_value() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: descriptor and typed destructor meet the channel contract.
        unsafe {
            let channel = hew_reply_channel_new_native(
                waker.descriptor(),
                Some(drop_reply),
                None,
                core::ptr::null(),
            );
            hew_reply_channel_retain(channel);
            drop(waker);
            let mut output = std::mem::MaybeUninit::<Reply>::uninit();
            assert_eq!(
                hew_reply_channel_poll_native(
                    channel,
                    size_of::<Reply>(),
                    output.as_mut_ptr().cast()
                ),
                -1
            );
            let sender = channel as usize;
            let sender_drops = drops.clone();
            std::thread::spawn(move || {
                let mut value = reply(&sender_drops);
                assert!(hew_reply(
                    sender as *mut HewReplyChannel,
                    (&raw mut value).cast(),
                    size_of::<Reply>()
                ));
            })
            .join()
            .unwrap();
            assert!(ready.take_ready());
            assert_eq!(Arc::strong_count(&ready), 1);
            assert_eq!(
                hew_reply_channel_poll_native(
                    channel,
                    size_of::<Reply>(),
                    output.as_mut_ptr().cast()
                ),
                0
            );
            hew_reply_channel_free(channel);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            drop_reply(output.as_mut_ptr().cast());
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn native_ask_cancel_detaches_waker_and_drops_late_owned_reply() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: the sender retains the channel after its receiver abandons it.
        unsafe {
            let channel = hew_reply_channel_new_native(
                waker.descriptor(),
                Some(drop_reply),
                None,
                core::ptr::null(),
            );
            hew_reply_channel_retain(channel);
            drop(waker);
            hew_reply_channel_cancel(channel);
            hew_reply_channel_free(channel);
            assert_eq!(Arc::strong_count(&ready), 1);
            let mut value = reply(&drops);
            assert!(!hew_reply(
                channel,
                (&raw mut value).cast(),
                size_of::<Reply>()
            ));
            assert!(!ready.take_ready());
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn native_ask_rejected_payload_size_keeps_reply_with_channel_cleanup() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: the expected size is deliberately wrong but output is never read.
        unsafe {
            let channel = hew_reply_channel_new_native(
                waker.descriptor(),
                Some(drop_reply),
                None,
                core::ptr::null(),
            );
            hew_reply_channel_retain(channel);
            let mut value = reply(&drops);
            assert!(hew_reply(
                channel,
                (&raw mut value).cast(),
                size_of::<Reply>()
            ));
            assert!(ready.take_ready());
            assert_eq!(
                hew_reply_channel_poll_native(channel, 0, ptr::null_mut()),
                AskError::PayloadSizeMismatch as i32
            );
            hew_reply_channel_free(channel);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn native_ask_failed_admission_consumes_request_without_orphaning_receiver() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: the unpublished malloc wrapper holds one initialized Reply.
        unsafe {
            let channel = hew_reply_channel_new_native(
                waker.descriptor(),
                Some(drop_reply),
                None,
                core::ptr::null(),
            );
            let payload = crate::mem::buf_try_alloc(size_of::<Reply>()).cast::<Reply>();
            assert!(!payload.is_null());
            payload.write(reply(&drops));
            assert_eq!(
                hew_actor_ask_submit_native(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    0,
                    payload.cast(),
                    size_of::<Reply>(),
                    drop_reply,
                    channel,
                ),
                AskError::ActorStopped as i32
            );
            assert_eq!(drops.load(Ordering::SeqCst), 1);
            assert!(!hew_reply_channel_is_ready(channel));
            hew_reply_channel_cancel(channel);
            hew_reply_channel_free(channel);
        }
    }

    #[test]
    fn native_ask_full_mailbox_preserves_request_and_reply_sender_reference() {
        use crate::mailbox::{self, OverflowPolicy, SendOutcome};
        let _runtime = crate::runtime_test_guard();
        for policy in [OverflowPolicy::Fail, OverflowPolicy::Block] {
            let (ready, waker) = Readiness::new();
            let drops = Arc::new(AtomicUsize::new(0));
            // SAFETY: the test owns the mailbox, request and both reply references.
            unsafe {
                let mailbox = mailbox::hew_mailbox_new_with_policy(1, policy);
                assert!(!mailbox.is_null());
                let mut filler = 1_i32;
                assert_eq!(
                    mailbox::hew_mailbox_send(
                        mailbox,
                        0,
                        (&raw mut filler).cast(),
                        size_of::<i32>()
                    ),
                    0
                );
                let channel = hew_reply_channel_new_native(
                    waker.descriptor(),
                    Some(drop_reply),
                    None,
                    core::ptr::null(),
                );
                hew_reply_channel_retain(channel);
                let payload = crate::mem::buf_try_alloc(size_of::<Reply>()).cast::<Reply>();
                assert!(!payload.is_null());
                payload.write(reply(&drops));
                let envelope = mailbox::hew_msg_envelope_new(
                    payload.cast(),
                    size_of::<Reply>(),
                    Some(drop_reply),
                );
                assert!(!envelope.is_null());
                assert!(matches!(
                    mailbox::try_admit_native_request(
                        &*mailbox,
                        1,
                        envelope,
                        channel.cast(),
                        true,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Failed
                ));
                mailbox::hew_mailbox_free(mailbox);
                assert!(!ready.take_ready());
                assert!(!hew_reply_channel_is_ready(channel));
                assert_eq!(drops.load(Ordering::SeqCst), 0);
                mailbox::hew_msg_envelope_release(envelope);
                assert_eq!(drops.load(Ordering::SeqCst), 1);
                // The rejected node did not retire its unpublished sender ref.
                hew_reply_channel_publish_crash_fallback(channel);
                assert!(ready.take_ready());
                assert_eq!(
                    hew_reply_channel_poll_native(channel, 0, ptr::null_mut()),
                    AskError::HandlerTrapped as i32
                );
                hew_reply_channel_free(channel);
            }
        }
    }

    #[test]
    fn native_ask_receiver_trap_and_orphan_are_distinct_terminal_outcomes() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, waker) = Readiness::new();
        // SAFETY: each branch retains exactly one sender reference for publication.
        unsafe {
            for orphan in [false, true] {
                let channel =
                    hew_reply_channel_new_native(waker.descriptor(), None, None, core::ptr::null());
                hew_reply_channel_retain(channel);
                if orphan {
                    hew_reply_channel_retire_orphaned_ask_sender_ref(channel);
                } else {
                    hew_reply_channel_publish_crash_fallback(channel);
                }
                assert_eq!(
                    hew_reply_channel_poll_native(channel, 0, ptr::null_mut()),
                    if orphan {
                        AskError::OrphanedAsk as i32
                    } else {
                        AskError::HandlerTrapped as i32
                    }
                );
                hew_reply_channel_free(channel);
            }
        }
    }

    #[test]
    fn native_reply_entry_points_fail_closed_on_null() {
        static DROPS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        unsafe extern "C" fn drop_payload(_p: *mut c_void) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }

        // SAFETY: every entry point rejects null safely; allocated payload is freed on failure.
        unsafe {
            assert!(hew_reply_channel_new_native(ptr::null(), None, None, ptr::null()).is_null());
            assert_eq!(
                hew_reply_channel_status_native(ptr::null_mut(), 8),
                AskError::SendFailed as i32
            );
            assert_eq!(
                hew_reply_channel_poll_native(ptr::null_mut(), 8, ptr::null_mut()),
                AskError::SendFailed as i32
            );

            // Null `output` with non-zero expected_size rejects before consuming ready payload.
            let (_ready, waker) = Readiness::new();
            let ch = hew_reply_channel_new_native(waker.descriptor(), None, None, ptr::null());
            hew_reply_channel_retain(ch);
            let mut v = 42_u64;
            assert!(hew_reply(ch, (&raw mut v).cast(), size_of::<u64>()));
            assert_eq!(
                hew_reply_channel_poll_native(ch, size_of::<u64>(), ptr::null_mut()),
                AskError::SendFailed as i32
            );
            // Payload must still be present and consumable afterward.
            let mut out = 0_u64;
            assert_eq!(
                hew_reply_channel_poll_native(ch, size_of::<u64>(), (&raw mut out).cast()),
                AskError::None as i32
            );
            assert_eq!(out, 42);
            hew_reply_channel_free(ch);

            // Null `channel` to hew_actor_ask_submit_native drops and frees payload.
            DROPS.store(0, Ordering::SeqCst);
            let buf = crate::mem::buf_try_alloc(8);
            assert!(!buf.is_null());
            assert_eq!(
                hew_actor_ask_submit_native(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    1,
                    buf,
                    8,
                    drop_payload,
                    ptr::null_mut(),
                ),
                AskError::SendFailed as i32
            );
            assert_eq!(DROPS.load(Ordering::SeqCst), 1);

            // hew_actor_reply_native with null payload and non-zero size fails safely without UB.
            let ch2 = hew_reply_channel_new_native(waker.descriptor(), None, None, ptr::null());
            hew_reply_channel_retain(ch2);
            let _ctx = TestExecutionContext::install(HewExecutionContext {
                reply_channel: ch2.cast(),
                ..HewExecutionContext::default()
            });
            assert!(hew_actor_reply_native(ptr::null_mut(), 16, None, None).is_null());
            assert_eq!(
                hew_reply_channel_poll_native(ch2, 0, ptr::null_mut()),
                AskError::SendFailed as i32
            );
            hew_reply_channel_free(ch2);

            // Null `payload` to hew_actor_ask_submit_native skips `drop_payload` on null channel
            // and fails closed on non-zero size.
            DROPS.store(0, Ordering::SeqCst);
            assert_eq!(
                hew_actor_ask_submit_native(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    1,
                    ptr::null_mut(),
                    0,
                    drop_payload,
                    ptr::null_mut(),
                ),
                AskError::SendFailed as i32
            );
            assert_eq!(DROPS.load(Ordering::SeqCst), 0);

            let ch3 = hew_reply_channel_new_native(waker.descriptor(), None, None, ptr::null());
            hew_reply_channel_retain(ch3);
            assert_eq!(
                hew_actor_ask_submit_native(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    1,
                    ptr::null_mut(),
                    16,
                    drop_payload,
                    ch3,
                ),
                AskError::SendFailed as i32
            );
            assert_eq!(DROPS.load(Ordering::SeqCst), 0);
            hew_reply_channel_free(ch3);
            hew_reply_channel_free(ch3);
        }
    }
}
