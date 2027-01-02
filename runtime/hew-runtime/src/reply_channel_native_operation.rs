//! Checked reply publication retains its payload while destination providers pause.

use super::{release_gate, HewReplyChannel, NativeReplyOwner};
use crate::coro_state::{CoroStatus, HewCoroState};
use crate::owned_value_budget::{transfer::ValueTransfer, ValueOwner};
use crate::release_walker::{HewReleaseCursor, ReleaseItem};
use crate::wake::OwnedWaker;
use hew_cabi::managed::{HewManagedStorageVisitor, HewManagedValueDescriptor};
use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
use std::{ffi::c_void, ptr, sync::atomic::Ordering};

#[derive(Debug)]
struct ReplyPayload {
    value: *mut c_void,
    layout: *const HewValueLayout,
}

unsafe extern "C" fn visit_payload(
    slot: *const c_void,
    visitor: *const HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: an operation pins this internal typed payload view during each walk.
    unsafe {
        let payload = &*slot.cast::<ReplyPayload>();
        if payload.value.is_null() {
            return 0;
        }
        let width = match crate::owned_value_budget::visit::slot_bytes(&*payload.layout) {
            Ok(width) => width,
            Err(failure) => return failure,
        };
        match crate::owned_value_budget::visit::storage(visitor, payload.value, width) {
            hew_cabi::managed::DESCEND => {
                hew_cabi::managed::visit_value(&*payload.layout, payload.value, visitor)
            }
            hew_cabi::managed::SKIP_DESCENDANTS => 0,
            failure => failure,
        }
    }
}

static PAYLOAD_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
    slot_bytes: 0,
    visit: Some(visit_payload),
};
static PAYLOAD_LAYOUT: HewValueLayout = HewValueLayout {
    size: size_of::<ReplyPayload>(),
    align: align_of::<ReplyPayload>(),
    ownership_kind: HewTypeOwnershipKind::Plain,
    release_flags: 0,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    managed: &raw const PAYLOAD_MANAGED,
    code_owner: ptr::null(),
};

/// One sender reference and one typed reply until publication or consuming cleanup.
#[derive(Debug)]
pub struct HewNativeReply {
    payload: ReplyPayload,
    inline_value: [u8; super::super::slot::INLINE_BYTES],
    is_inline: bool,
    owner: Option<ValueOwner>,
    channel: *mut HewReplyChannel,
    transfer: Option<ValueTransfer>,
    terminal: bool,
    taken: bool,
    code: crate::code_owner::CodeRoot,
}

impl HewNativeReply {
    /// Move an inline reply into its own allocation. A budgeted receiver's
    /// transfer walk charges only that allocation, so an inline reply would
    /// reach it uncharged. False when the allocation fails.
    unsafe fn materialize_inline(&mut self) -> bool {
        if !self.is_inline {
            return true;
        }
        // SAFETY: the operation retains its immutable reply layout.
        let size = unsafe { (*self.payload.layout).size };
        // SAFETY: a fresh sized-block allocation of the reply's exact size.
        let value = unsafe { super::super::alloc_reply_buffer(size) };
        if value.is_null() {
            return false;
        }
        // SAFETY: `inline_value` holds `size` initialized plain bytes.
        unsafe { ptr::copy_nonoverlapping(self.inline_value.as_ptr(), value.cast::<u8>(), size) };
        self.payload.value = value;
        self.is_inline = false;
        true
    }

    /// Hand the reply to the receiver under the channel's publication lock.
    /// An inline reply implies an unbudgeted receiver, so its bytes need no
    /// ownership record.
    unsafe fn publish(&mut self, channel: *mut HewReplyChannel, native: &mut NativeReplyOwner) {
        // SAFETY: the caller holds `native`, the channel's publication lock,
        // and the sender reference that keeps `channel` live.
        unsafe {
            let size = (*self.payload.layout).size;
            if self.is_inline {
                (*channel)
                    .reply
                    .deposit_inline(self.inline_value.as_ptr(), size);
            } else {
                let value = ptr::replace(&raw mut self.payload.value, ptr::null_mut());
                (*channel).reply.deposit(value, size);
                native.payload_owned = true;
                (*channel).payload_owned.store(true, Ordering::Release);
            }
            // A caller can observe readiness without waiting for the wake.
            // End the reported turn first, while retaining worker ownership
            // until the adapter and its activation finish.
            if let Some(actor) = crate::turn_wait::turn_actor() {
                actor
                    .turn()
                    .set_dispatch(crate::actor_native::wait_graph::DispatchKind::Replied);
            }
            (*channel).reply.publish();
        }
        self.taken = true;
    }
}

/// Reserve the reply wrapper before consuming the handler's initialized result.
/// # Safety
/// The result matches the immutable layout and remains owned by the caller on
/// a null return. A successful return consumes it into the returned operation.
///
/// # Panics
/// Panics if the retained reply operation violates its internal lifecycle contract.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_reply_start_native(
    value: *mut c_void,
    layout: *const HewValueLayout,
    _parent: *mut HewCoroState,
    out_status: *mut i32,
) -> *mut HewNativeReply {
    if out_status.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: generated code lends the initialized result and writable status.
    unsafe {
        out_status.write(0);
        if layout.is_null() || ((*layout).size != 0 && value.is_null()) {
            out_status.write(hew_cabi::managed::UNDESCRIBED);
            return ptr::null_mut();
        }
        let owner = crate::owned_value_budget::current_owner();
        let width = if owner.is_some() {
            match crate::owned_value_budget::visit::slot_bytes(&*layout) {
                Ok(width) => width,
                Err(failure) => {
                    out_status.write(failure);
                    return ptr::null_mut();
                }
            }
        } else {
            0
        };
        let Ok(reservation) = owner
            .as_ref()
            .map(|owner| owner.reserve_new(width))
            .transpose()
        else {
            out_status.write(hew_cabi::managed::HEAP_EXCEEDED);
            return ptr::null_mut();
        };
        let size = (*layout).size;
        let can_inline = owner.is_none()
            && size > 0
            && size <= super::super::slot::INLINE_BYTES
            && (*layout).ownership_kind == HewTypeOwnershipKind::Plain
            && (*layout).drop_fn.is_none()
            && (*layout).release_start.is_none();
        let mut inline_value = [0u8; super::super::slot::INLINE_BYTES];
        let copied = if size == 0 || can_inline {
            if can_inline {
                ptr::copy_nonoverlapping(value.cast::<u8>(), inline_value.as_mut_ptr(), size);
            }
            ptr::null_mut()
        } else {
            super::super::alloc_reply_buffer(size)
        };
        if size != 0 && !can_inline && copied.is_null() {
            out_status.write(hew_cabi::managed::HEAP_EXCEEDED);
            return ptr::null_mut();
        }
        if !copied.is_null() {
            ptr::copy_nonoverlapping(value.cast::<u8>(), copied.cast::<u8>(), size);
        }
        let operation = crate::recycle::boxed(
            &REPLIES,
            HewNativeReply {
                payload: ReplyPayload {
                    value: copied,
                    layout,
                },
                inline_value,
                is_inline: can_inline,
                owner: owner.clone(),
                channel: ptr::null_mut(),
                transfer: None,
                terminal: false,
                taken: false,
                code: crate::code_owner::CodeRoot::acquire((*layout).code_owner),
            },
        );
        if let Some(reservation) = reservation {
            if let Err(failure) = reservation
                .commit_value(&PAYLOAD_LAYOUT, ptr::from_ref(&(*operation).payload).cast())
            {
                crate::mem::buf_free(copied);
                (*operation).payload.value = ptr::null_mut();
                (*operation).taken = true;
                drop(Box::from_raw(operation));
                out_status.write(failure);
                return ptr::null_mut();
            }
            owner
                .as_ref()
                .unwrap()
                .release_value(&*layout, value)
                .unwrap_or_else(|_| std::process::abort());
        }
        (*operation).channel = crate::execution_context::hew_get_reply_channel().cast();
        if !(*operation).channel.is_null() {
            crate::execution_context::mark_current_reply_channel_consumed(
                (*operation).channel.cast(),
            );
        }
        operation
    }
}

/// Complete a handler reply synchronously when possible, returning null; return
/// a pending [`HewNativeReply`] only when publication must wait for room or a
/// concurrent receiver transfer.
///
/// Return contract:
/// - Non-null `*mut HewNativeReply`: `value` was consumed into the returned
///   operation, which the caller must drive through [`hew_actor_reply_poll_native`],
///   [`hew_actor_reply_take_cleanup_native`], and [`hew_actor_reply_free_native`].
/// - Null with `*out_status != 0`: preflight failed before consuming `value`
///   (e.g. sender `HEAP_EXCEEDED`); the caller retains ownership of `value`.
/// - Null with `*out_status == 0`: publication is complete; the caller must
///   drain `*out_cleanup` if non-null.
///
/// # Safety
/// `value` matches the immutable `layout` and remains owned by the caller on a
/// null return with `*out_status != 0`. `out_status` and `out_cleanup` must be
/// disjoint writable output slots.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_actor_reply_direct_native(
    value: *mut c_void,
    layout: *const HewValueLayout,
    out_status: *mut i32,
    out_cleanup: *mut *mut HewReleaseCursor,
) -> *mut HewNativeReply {
    if out_status.is_null() || out_cleanup.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: generated code supplies writable output slots.
    unsafe {
        out_status.write(0);
        out_cleanup.write(ptr::null_mut());
        if layout.is_null() || ((*layout).size != 0 && value.is_null()) {
            out_status.write(hew_cabi::managed::UNDESCRIBED);
            return ptr::null_mut();
        }
        // A one-way message to a handler without a result has nothing to publish.
        if (*layout).size == 0 && crate::execution_context::hew_get_reply_channel().is_null() {
            return ptr::null_mut();
        }
        let operation = hew_actor_reply_start_native(value, layout, ptr::null_mut(), out_status);
        if operation.is_null() {
            return ptr::null_mut();
        }
        if poll_native_inner(operation, None) == CoroStatus::Complete as i32 {
            out_cleanup.write(hew_actor_reply_take_cleanup_native(operation));
            hew_actor_reply_free_native(operation);
            ptr::null_mut()
        } else {
            operation
        }
    }
}

/// Shared reply state machine used by both [`hew_actor_reply_poll_native`]
/// (`parent = Some(state)`) and [`hew_actor_reply_direct_native`]
/// (`parent = None`, non-blocking probe).
#[expect(
    clippy::too_many_lines,
    reason = "checked reply polling sequences terminal, cancel, and transfer gates"
)]
unsafe fn poll_native_inner(
    operation: *mut HewNativeReply,
    parent: Option<*mut HewCoroState>,
) -> i32 {
    if operation.is_null() {
        return CoroStatus::Complete as i32;
    }
    // SAFETY: the caller owns this operation until terminal cleanup.
    unsafe {
        let identity = operation as usize;
        let operation = &mut *operation;
        if operation.terminal {
            return CoroStatus::Complete as i32;
        }
        let channel = operation.channel;
        if channel.is_null() {
            operation.terminal = true;
            return CoroStatus::Complete as i32;
        }
        let waker_ptr = match parent {
            Some(parent) if parent.is_null() => {
                operation.transfer = None;
                release_gate(channel, identity);
                operation.channel = ptr::null_mut();
                super::super::hew_reply_channel_publish_task_failed(channel);
                operation.terminal = true;
                return CoroStatus::Complete as i32;
            }
            Some(parent) => {
                if crate::coro_state::hew_coro_state_is_cancelled(parent) != 0 {
                    operation.transfer = None;
                    release_gate(channel, identity);
                    operation.channel = ptr::null_mut();
                    // The established cancellation publisher retires this sender ref
                    // and wakes both checked and foreign-thread reply observers.
                    super::super::hew_reply_channel_publish_cancelled(channel);
                    operation.terminal = true;
                    return CoroStatus::Complete as i32;
                }
                if (*channel).cancelled.load(Ordering::Acquire) {
                    operation.transfer = None;
                    release_gate(channel, identity);
                    operation.terminal = true;
                    return CoroStatus::Complete as i32;
                }
                let waker_ptr = crate::coro_state::hew_coro_state_waker(parent);
                if waker_ptr.is_null() {
                    operation.transfer = None;
                    release_gate(channel, identity);
                    operation.channel = ptr::null_mut();
                    super::super::hew_reply_channel_publish_task_failed(channel);
                    operation.terminal = true;
                    return CoroStatus::Complete as i32;
                }
                Some(waker_ptr)
            }
            None => {
                if crate::turn_poll::cancellation_is_pending() {
                    operation.transfer = None;
                    release_gate(channel, identity);
                    operation.channel = ptr::null_mut();
                    super::super::hew_reply_channel_publish_cancelled(channel);
                    operation.terminal = true;
                    return CoroStatus::Complete as i32;
                }
                if (*channel).cancelled.load(Ordering::Acquire) {
                    operation.transfer = None;
                    release_gate(channel, identity);
                    operation.terminal = true;
                    return CoroStatus::Complete as i32;
                }
                None
            }
        };
        // Fast path: when no transfer gate is active and the reply transfer is
        // inert, publish directly in one lock acquisition without retaining a
        // publisher waker or entering/leaving the transfer gate.
        let (destination, binding) = {
            let mut owner = (*channel).native.lock();
            if !owner.has_active_gate()
                && operation.transfer.is_none()
                && crate::owned_value_budget::transfer::is_inert(
                    operation.owner.as_ref(),
                    owner.value_owner.as_ref(),
                    operation.payload.layout,
                )
            {
                if !(*channel).cancelled.load(Ordering::Acquire) {
                    operation.publish(channel, &mut owner);
                }
                let wake = owner.waker.take();
                drop(owner);
                operation.terminal = true;
                if let Some(wake) = wake {
                    wake.wake();
                }
                return CoroStatus::Complete as i32;
            }
            if let Some(waker_ptr) = waker_ptr {
                let wake = OwnedWaker::retain(&*waker_ptr);
                if !owner.claim(identity, Some(wake)) {
                    return CoroStatus::Pending as i32;
                }
            } else if owner.has_active_gate() || !owner.claim(identity, None) {
                return CoroStatus::Pending as i32;
            }
            (owner.value_owner.clone(), owner.binding.clone())
        };
        let inert = operation.transfer.is_none()
            && crate::owned_value_budget::transfer::is_inert(
                operation.owner.as_ref(),
                destination.as_ref(),
                operation.payload.layout,
            );
        if operation.transfer.is_none() && !inert {
            if !operation.materialize_inline() {
                // The inline bytes own nothing, so the failure publishes no
                // payload and leaves nothing for cleanup.
                let wake = {
                    let mut owner = (*channel).native.lock();
                    if !(*channel).cancelled.load(Ordering::Acquire) {
                        super::super::hew_reply_channel_mark_allocation_failed(channel);
                        (*channel).reply.publish();
                    }
                    operation.taken = true;
                    owner.waker.take()
                };
                release_gate(channel, identity);
                operation.terminal = true;
                if let Some(wake) = wake {
                    wake.wake();
                }
                return CoroStatus::Complete as i32;
            }
            let mut transfer = ValueTransfer::begin(
                operation.owner.clone(),
                destination.clone(),
                &raw const PAYLOAD_LAYOUT,
                ptr::from_ref(&operation.payload).cast(),
            );
            transfer.set_destination_binding(binding);
            if let Some(waker_ptr) = waker_ptr {
                transfer.set_waker(OwnedWaker::retain(&*waker_ptr));
            }
            operation.transfer = Some(transfer);
        }
        // An inert transfer has no graph to prepare or commit.
        match operation
            .transfer
            .as_mut()
            .map_or(Ok(true), |transfer| transfer.poll_prepare())
        {
            Ok(false) => {
                if waker_ptr.is_none() {
                    // Direct probe has no waker; abort the tentative prepare
                    // and release the gate so the coroutine wait path enters
                    // with its real waker.
                    operation.transfer = None;
                    release_gate(channel, identity);
                }
                return CoroStatus::Pending as i32;
            }
            Err(_) => {
                operation.transfer = None;
                release_gate(channel, identity);
                operation.terminal = true;
                if let Some(owner) = destination {
                    owner.heap_exceeded();
                }
                return CoroStatus::Complete as i32;
            }
            Ok(true) => {}
        }
        if let Some(transfer) = operation.transfer.take() {
            transfer.commit().unwrap_or_else(|_| std::process::abort());
        }
        operation.owner = destination;
        let wake = {
            let mut owner = (*channel).native.lock();
            if !(*channel).cancelled.load(Ordering::Acquire) {
                operation.publish(channel, &mut owner);
            }
            owner.waker.take()
        };
        release_gate(channel, identity);
        operation.terminal = true;
        if let Some(wake) = wake {
            wake.wake();
        }
        CoroStatus::Complete as i32
    }
}

/// Poll publication without blocking the current scheduler worker.
/// Recipient quota refusal terminates normally and leaves the value for cleanup.
/// # Safety
/// Operation and parent invocation remain exclusively borrowed through the poll.
///
/// # Panics
/// Panics if the retained reply operation violates its internal lifecycle contract.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_actor_reply_poll_native(
    operation: *mut HewNativeReply,
    parent: *mut HewCoroState,
) -> i32 {
    // SAFETY: forwarded from caller.
    unsafe { poll_native_inner(operation, Some(parent)) }
}

unsafe fn free_reply_storage(value: *mut c_void) {
    // SAFETY: the cursor has finished every typed child and ends this backing.
    unsafe { crate::mem::buf_free(value) };
}

/// Hand an unpublished result to the existing typed consuming cleanup walker.
/// # Safety
/// Publication is terminal and this function is called once before free.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_reply_take_cleanup_native(
    operation: *mut HewNativeReply,
) -> *mut HewReleaseCursor {
    if operation.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: terminal ownership belongs exclusively to this checked continuation.
    unsafe {
        let operation = &mut *operation;
        if !operation.terminal {
            eprintln!("fatal: hew_actor_reply_take_cleanup_native called before terminal");
            std::process::abort();
        }
        if operation.taken {
            return ptr::null_mut();
        }
        operation.taken = true;
        let value = ptr::replace(&raw mut operation.payload.value, ptr::null_mut());
        if value.is_null() {
            return ptr::null_mut();
        }
        release_payload(
            value,
            &*operation.payload.layout,
            operation.owner.clone(),
            operation.code.clone(),
        )
    }
}

pub(super) unsafe fn release_payload(
    value: *mut c_void,
    layout: &HewValueLayout,
    owner: Option<ValueOwner>,
    code: crate::code_owner::CodeRoot,
) -> *mut HewReleaseCursor {
    // SAFETY: the caller transfers one initialized typed reply allocation.
    unsafe {
        let width = crate::owned_value_budget::visit::slot_bytes(layout)
            .unwrap_or_else(|_| std::process::abort());
        let cursor = HewReleaseCursor::new(vec![
            ReleaseItem::CodeRoot(code),
            ReleaseItem::ManagedBacking {
                pointer: value,
                bytes: width,
                free: free_reply_storage,
            },
            ReleaseItem::Value {
                slot: value,
                layout: *layout,
            },
        ]);
        (*cursor).set_value_owner(owner);
        cursor
    }
}

/// Release a terminal operation after taking its remaining cleanup obligations.
/// # Safety
/// The caller owns this operation and has stopped polling it.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_actor_reply_free_native(operation: *mut HewNativeReply) {
    if operation.is_null() {
        return;
    }
    // SAFETY: the caller transfers one final operation owner.
    unsafe {
        let op = &mut *operation;
        if !(op.terminal && op.taken && op.transfer.is_none()) {
            eprintln!("fatal: hew_actor_reply_free_native called out of lifecycle order");
            std::process::abort();
        }
        let channel = std::mem::replace(&mut op.channel, ptr::null_mut());
        crate::recycle::free_boxed(&REPLIES, operation);
        if !channel.is_null() {
            super::super::hew_reply_channel_free(channel);
        }
    }
}

thread_local! {
    /// Retired reply-operation blocks, reused by the next reply on this thread.
    static REPLIES: crate::recycle::BoxCache<HewNativeReply> =
        const { crate::recycle::BoxCache::new() };
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};
    use crate::wake::blocking::Readiness;

    static SCALAR_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: None,
    };
    static SCALAR: HewValueLayout = HewValueLayout {
        size: 8,
        align: 8,
        managed: &raw const SCALAR_MANAGED,
        ..PAYLOAD_LAYOUT
    };

    unsafe extern "C" fn visit_channel(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: this fixture retains the receiving channel through each walk.
        unsafe {
            super::super::visit_managed_reply(slot.cast::<*mut HewReplyChannel>().read(), visitor)
        }
    }
    static CHANNEL_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 0,
        visit: Some(visit_channel),
    };
    static CHANNEL: HewValueLayout = HewValueLayout {
        size: size_of::<*mut HewReplyChannel>(),
        align: align_of::<*mut HewReplyChannel>(),
        managed: &raw const CHANNEL_MANAGED,
        ..PAYLOAD_LAYOUT
    };

    /// Keep the activation on its worker across publication. The caller can
    /// already have returned from main while the adapter still owns its frame.
    #[test]
    fn a_delivered_reply_ends_the_reported_handler_before_worker_release() {
        use crate::actor_native::wait_graph::DispatchKind;
        use crate::internal::types::HewActorState;
        use crate::test_actor::{stub_actor, TrackedTestActor};

        let _runtime = crate::runtime_test_guard();
        let mut actor = stub_actor();
        actor.native = Some(crate::actor_native::NativeActor::default());
        let actor = TrackedTestActor::install(actor);
        actor
            .actor_state
            .store(HewActorState::Running as i32, Ordering::Release);
        actor.turn().set_dispatch(DispatchKind::Ordinary);
        let (ready, wake) = Readiness::new();
        // SAFETY: the fixture pins the actor, both channel references and
        // the checked invocation until the adapter and receiver finish.
        unsafe {
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                actor: actor.ptr(),
                actor_id: actor.id,
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::actor_native::hew_actor_coro_state_new();
            let mut value = 42_u64;
            let mut status = -1;
            let reply = hew_actor_reply_start_native(
                (&raw mut value).cast(),
                &raw const SCALAR,
                parent,
                &raw mut status,
            );
            assert!(!reply.is_null());
            assert!(crate::program_end::census()
                .actors
                .iter()
                .any(|a| a.id == actor.id && a.running));
            assert_eq!(
                hew_actor_reply_poll_native(reply, parent),
                CoroStatus::Complete as i32
            );
            assert!(ready.take_ready());
            let mut output = 0_u64;
            assert_eq!(
                super::super::hew_reply_channel_poll_native(channel, 8, (&raw mut output).cast()),
                0
            );
            assert_eq!(output, value);
            let work = crate::program_end::census();
            assert!(hew_actor_reply_take_cleanup_native(reply).is_null());
            hew_actor_reply_free_native(reply);
            super::super::super::hew_reply_channel_free(channel);
            crate::actor_native::hew_actor_coro_finish(parent, ptr::null_mut());
            assert!(!work.actors.iter().any(|a| a.id == actor.id), "{work:?}");
        }
    }

    #[test]
    fn publication_waits_for_receiver_transfer_and_uses_its_new_account() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let source = ValueOwner::new(Some(8));
        let original = ValueOwner::new(Some(8));
        let destination = ValueOwner::new(Some(8));
        // SAFETY: the fixture owns both channel references and every typed slot.
        unsafe {
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(original.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const SCALAR,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 42_u64;
            let mut status = -1;
            let operation =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_start_native(
                        (&raw mut value).cast(),
                        &raw const SCALAR,
                        parent,
                        &raw mut status,
                    )
                });
            assert!(!operation.is_null());
            assert_eq!(status, 0);
            assert_eq!(source.live_bytes(), 8);
            let mut transfer = ValueTransfer::begin(
                Some(original.clone()),
                Some(destination.clone()),
                &raw const CHANNEL,
                (&raw const channel).cast(),
            );
            transfer.set_waker(OwnedWaker::retain(wake.descriptor()));
            assert!(transfer.poll_prepare().unwrap());
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Pending as i32
            );
            assert_eq!(source.live_bytes(), 8);
            assert_eq!(destination.live_bytes(), 0);
            transfer.commit().unwrap();
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Complete as i32
            );
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(original.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), 8);
            assert!(hew_actor_reply_take_cleanup_native(operation).is_null());
            hew_actor_reply_free_native(operation);
            let mut output = 0_u64;
            assert_eq!(
                super::super::hew_reply_channel_poll_native(channel, 8, (&raw mut output).cast()),
                0
            );
            assert_eq!(output, 42);
            assert_eq!(destination.live_bytes(), 0);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn inline_reply_is_charged_to_a_budgeted_receiver() {
        let _runtime = crate::runtime_test_guard();
        for limit in [8, 7] {
            let (_ready, wake) = Readiness::new();
            let destination = ValueOwner::new(Some(limit));
            // SAFETY: the fixture owns both channel references and the reply.
            unsafe {
                let channel =
                    crate::owned_value_budget::with_value_owner(&Some(destination.clone()), || {
                        super::super::hew_reply_channel_new_native(
                            wake.descriptor(),
                            None,
                            None,
                            &raw const SCALAR,
                        )
                    });
                super::super::super::hew_reply_channel_retain(channel);
                let _context = TestExecutionContext::install(HewExecutionContext {
                    reply_channel: channel.cast(),
                    ..HewExecutionContext::default()
                });
                let parent =
                    crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
                let mut value = 42_u64;
                let mut status = -1;
                // An unbudgeted replier keeps a small plain reply inline.
                let operation = hew_actor_reply_start_native(
                    (&raw mut value).cast(),
                    &raw const SCALAR,
                    parent,
                    &raw mut status,
                );
                assert_eq!(status, 0);
                assert!((*operation).is_inline);
                assert_eq!(
                    hew_actor_reply_poll_native(operation, parent),
                    CoroStatus::Complete as i32
                );
                let cleanup = hew_actor_reply_take_cleanup_native(operation);
                if limit == 8 {
                    assert!(cleanup.is_null());
                    assert_eq!(destination.live_bytes(), 8);
                    let mut output = 0_u64;
                    assert_eq!(
                        super::super::hew_reply_channel_poll_native(
                            channel,
                            8,
                            (&raw mut output).cast()
                        ),
                        0
                    );
                    assert_eq!(output, 42);
                } else {
                    // The refused reply stays with its replier for cleanup.
                    assert!(!cleanup.is_null());
                    crate::release_walker::hew_release_sync(cleanup);
                    assert_eq!(
                        super::super::hew_reply_channel_status_native(channel, 8),
                        -1
                    );
                }
                assert_eq!(destination.live_bytes(), 0);
                hew_actor_reply_free_native(operation);
                super::super::super::hew_reply_channel_free(channel);
                crate::coro_state::hew_coro_state_free(parent);
            }
        }
    }

    #[test]
    fn inline_reply_that_cannot_move_publishes_an_allocation_failure() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let destination = ValueOwner::new(Some(8));
        // SAFETY: the fixture owns both channel references and the reply.
        unsafe {
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(destination.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const SCALAR,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 42_u64;
            let mut status = -1;
            let operation = hew_actor_reply_start_native(
                (&raw mut value).cast(),
                &raw const SCALAR,
                parent,
                &raw mut status,
            );
            assert!((*operation).is_inline);
            super::super::super::FORCE_REPLY_ALLOC_FAILURE.with(|forced| forced.set(true));
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Complete as i32
            );
            assert_eq!(
                super::super::hew_reply_channel_status_native(channel, 8),
                crate::internal::types::AskError::SendFailed as i32
            );
            assert_eq!(destination.live_bytes(), 0);
            assert!(hew_actor_reply_take_cleanup_native(operation).is_null());
            hew_actor_reply_free_native(operation);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn refused_reply_wrapper_preserves_the_initialized_handler_value() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let source = ValueOwner::new(Some(7));
        // SAFETY: the fixture retains the input and invocation through refusal.
        unsafe {
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 42_u64;
            let mut status = 0;
            let operation =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_start_native(
                        (&raw mut value).cast(),
                        &raw const SCALAR,
                        parent,
                        &raw mut status,
                    )
                });
            assert!(operation.is_null());
            assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
            assert_eq!(value, 42);
            assert_eq!(source.live_bytes(), 0);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn cancelled_publisher_stops_waiting_for_receiver_transfer() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let source = ValueOwner::new(Some(8));
        let destination = ValueOwner::new(Some(8));
        // SAFETY: both channel references and the receiver transfer remain pinned.
        unsafe {
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 42_u64;
            let mut status = -1;
            let operation =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_start_native(
                        (&raw mut value).cast(),
                        &raw const SCALAR,
                        parent,
                        &raw mut status,
                    )
                });
            assert_eq!(status, 0);
            let mut transfer = ValueTransfer::begin(
                None,
                Some(destination.clone()),
                &raw const CHANNEL,
                (&raw const channel).cast(),
            );
            transfer.set_waker(OwnedWaker::retain(wake.descriptor()));
            assert!(transfer.poll_prepare().unwrap());
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Pending as i32
            );
            crate::coro_state::hew_coro_state_cancel(parent);
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Complete as i32
            );
            assert_eq!(
                super::super::hew_reply_channel_status_native(channel, 8),
                crate::internal::types::AskError::Cancelled as i32
            );
            assert_eq!(source.live_bytes(), 8);
            let cursor = hew_actor_reply_take_cleanup_native(operation);
            let mut cleanup = crate::release_walker::ReleaseDriver::new(cursor);
            assert!(cleanup.poll(parent));
            assert_eq!(source.live_bytes(), 0);
            drop(cleanup);
            hew_actor_reply_free_native(operation);
            drop(transfer);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn recipient_refusal_keeps_the_reply_charged_until_sender_cleanup() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let source = ValueOwner::new(Some(8));
        let destination = ValueOwner::new(Some(0));
        // SAFETY: the fixture owns both channel references and drains the reply.
        unsafe {
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(destination.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const SCALAR,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 42_u64;
            let mut status = -1;
            let operation =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_start_native(
                        (&raw mut value).cast(),
                        &raw const SCALAR,
                        parent,
                        &raw mut status,
                    )
                });
            assert_eq!(status, 0);
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Complete as i32
            );
            assert_eq!(source.live_bytes(), 8);
            assert_eq!(destination.live_bytes(), 0);
            let cleanup = hew_actor_reply_take_cleanup_native(operation);
            assert!(!cleanup.is_null());
            crate::release_walker::hew_release_sync(cleanup);
            assert_eq!(source.live_bytes(), 0);
            hew_actor_reply_free_native(operation);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    unsafe extern "C" fn cancel_after_adoption(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: this controlled provider transition models cancellation after
        // adoption and before the publisher can acquire its publication lock.
        unsafe {
            if (*visitor).kind == hew_cabi::managed::HewManagedWalkKind::ResumeTransfer {
                super::super::super::hew_reply_channel_cancel(
                    slot.cast::<*mut HewReplyChannel>().read(),
                );
            }
        }
        0
    }

    #[test]
    fn cancellation_after_adoption_cleans_the_destination_owned_wrapper() {
        #[repr(C)]
        struct Payload {
            channel: *mut HewReplyChannel,
            expected: *const ValueOwner,
        }
        unsafe extern "C-unwind" fn close(slot: *mut c_void) {
            // SAFETY: this fixture retains the expected account through cleanup.
            let expected = unsafe { &*(*slot.cast::<Payload>()).expected };
            assert!(crate::owned_value_budget::current_owner()
                .unwrap()
                .same_account(expected));
        }
        static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 16,
            visit: Some(cancel_after_adoption),
        };
        static LAYOUT: HewValueLayout = HewValueLayout {
            size: size_of::<Payload>(),
            align: align_of::<Payload>(),
            managed: &raw const MANAGED,
            drop_fn: Some(close),
            ..SCALAR
        };
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        let source = ValueOwner::new(Some(16));
        let destination = ValueOwner::new(Some(16));
        // SAFETY: the fixture pins the channel until the cancelled publisher drains.
        unsafe {
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(destination.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const LAYOUT,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = Payload {
                channel,
                expected: &raw const destination,
            };
            let mut status = -1;
            let operation =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_start_native(
                        (&raw mut value).cast(),
                        &raw const LAYOUT,
                        parent,
                        &raw mut status,
                    )
                });
            assert_eq!(status, 0);
            assert_eq!(
                hew_actor_reply_poll_native(operation, parent),
                CoroStatus::Complete as i32
            );
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), 16);
            let cleanup = hew_actor_reply_take_cleanup_native(operation);
            assert!(!cleanup.is_null());
            let mut driver = crate::release_walker::ReleaseDriver::new(cleanup);
            assert!(driver.poll(parent));
            assert!(driver.take_fault().is_null());
            drop(driver);
            assert_eq!(destination.live_bytes(), 0);
            hew_actor_reply_free_native(operation);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn reply_operation_entry_points_fail_closed_on_null() {
        static NON_ZERO_LAYOUT: HewValueLayout = HewValueLayout { size: 8, ..SCALAR };
        // SAFETY: all guarded C entry points handle null inputs without UB.
        unsafe {
            let mut status = 0_i32;
            assert!(hew_actor_reply_start_native(
                ptr::null_mut(),
                ptr::null(),
                ptr::null_mut(),
                ptr::null_mut(),
            )
            .is_null());
            assert!(hew_actor_reply_start_native(
                ptr::null_mut(),
                ptr::null(),
                ptr::null_mut(),
                &raw mut status,
            )
            .is_null());
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);

            status = 0;
            assert!(hew_actor_reply_start_native(
                ptr::null_mut(),
                &raw const NON_ZERO_LAYOUT,
                ptr::null_mut(),
                &raw mut status,
            )
            .is_null());
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);

            assert_eq!(
                hew_actor_reply_poll_native(ptr::null_mut(), ptr::null_mut()),
                CoroStatus::Complete as i32
            );
            assert!(hew_actor_reply_take_cleanup_native(ptr::null_mut()).is_null());
            hew_actor_reply_free_native(ptr::null_mut());
        }
    }

    #[test]
    fn poll_with_null_parent_completes_terminal_failure_without_aborting_cleanup() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        // SAFETY: fixture owns channel, parent coro state, value, and operation cleanly.
        unsafe {
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            let mut value = 99_u64;
            let mut status = -1;
            let operation = hew_actor_reply_start_native(
                (&raw mut value).cast(),
                &raw const SCALAR,
                parent,
                &raw mut status,
            );
            assert!(!operation.is_null());
            assert_eq!(status, 0);

            assert_eq!(
                hew_actor_reply_poll_native(operation, ptr::null_mut()),
                CoroStatus::Complete as i32
            );
            let cleanup = hew_actor_reply_take_cleanup_native(operation);
            if !cleanup.is_null() {
                let mut driver = crate::release_walker::ReleaseDriver::new(cleanup);
                assert!(driver.poll(parent));
                assert!(driver.take_fault().is_null());
                drop(driver);
            }
            hew_actor_reply_free_native(operation);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn direct_reply_publishes_inline_synchronously() {
        let _runtime = crate::runtime_test_guard();
        let (ready, wake) = Readiness::new();
        // SAFETY: fixture owns channel and value cleanly.
        unsafe {
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            {
                let _context = TestExecutionContext::install(HewExecutionContext {
                    reply_channel: channel.cast(),
                    ..HewExecutionContext::default()
                });
                let mut value = 77_u64;
                let mut status = -1;
                let mut cleanup = ptr::null_mut();
                let pending = hew_actor_reply_direct_native(
                    (&raw mut value).cast(),
                    &raw const SCALAR,
                    &raw mut status,
                    &raw mut cleanup,
                );
                assert!(pending.is_null());
                assert_eq!(status, 0);
                assert!(cleanup.is_null());
            }
            assert!(ready.take_ready());
            let mut output = 0_u64;
            assert_eq!(
                super::super::hew_reply_channel_poll_native(channel, 8, (&raw mut output).cast()),
                0
            );
            assert_eq!(output, 77);
            super::super::super::hew_reply_channel_free(channel);
        }
    }

    #[test]
    fn direct_reply_of_a_cancelled_turn_publishes_the_cancellation() {
        let _runtime = crate::runtime_test_guard();
        let (ready, wake) = Readiness::new();
        // SAFETY: fixture owns the channel, the token and the value.
        unsafe {
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            let token = crate::cancel_token::hew_cancel_token_new_child(ptr::null_mut());
            crate::cancel_token::hew_cancel_token_cancel(token, 1);
            {
                let _context = TestExecutionContext::install(HewExecutionContext {
                    reply_channel: channel.cast(),
                    cancel_token: token,
                    ..HewExecutionContext::default()
                });
                let mut value = 77_u64;
                let mut status = -1;
                let mut cleanup = ptr::null_mut();
                let pending = hew_actor_reply_direct_native(
                    (&raw mut value).cast(),
                    &raw const SCALAR,
                    &raw mut status,
                    &raw mut cleanup,
                );
                assert!(pending.is_null());
                assert_eq!(status, 0);
            }
            assert!(ready.take_ready());
            let mut output = 0_u64;
            assert_ne!(
                super::super::hew_reply_channel_poll_native(channel, 8, (&raw mut output).cast()),
                0
            );
            assert_eq!(output, 0);
            super::super::super::hew_reply_channel_free(channel);
            crate::cancel_token::hew_cancel_token_release(token);
        }
    }

    #[test]
    fn direct_reply_returns_pending_op_when_channel_is_gated() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        // SAFETY: fixture owns channel, value, transfer, and pending operation.
        unsafe {
            let source = ValueOwner::new(Some(8));
            let original = ValueOwner::new(Some(8));
            let destination = ValueOwner::new(Some(8));
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(original.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const SCALAR,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            let _context = TestExecutionContext::install(HewExecutionContext {
                reply_channel: channel.cast(),
                ..HewExecutionContext::default()
            });
            let mut transfer = ValueTransfer::begin(
                Some(original.clone()),
                Some(destination.clone()),
                &raw const CHANNEL,
                (&raw const channel).cast(),
            );
            transfer.set_waker(OwnedWaker::retain(wake.descriptor()));
            assert!(transfer.poll_prepare().unwrap());

            let mut value = 123_u64;
            let mut status = -1;
            let mut cleanup = ptr::null_mut();
            let pending =
                crate::owned_value_budget::with_value_owner(&Some(source.clone()), || {
                    hew_actor_reply_direct_native(
                        (&raw mut value).cast(),
                        &raw const SCALAR,
                        &raw mut status,
                        &raw mut cleanup,
                    )
                });
            assert!(!pending.is_null(), "gated channel must return pending op");
            assert_eq!(status, 0);
            assert!(cleanup.is_null());
            assert_eq!(source.live_bytes(), 8);
            assert_eq!(destination.live_bytes(), 0);

            let parent = crate::coro_state::hew_coro_state_new(wake.descriptor(), ptr::null_mut());
            assert_eq!(
                hew_actor_reply_poll_native(pending, parent),
                CoroStatus::Pending as i32
            );
            transfer.commit().unwrap();
            assert_eq!(
                hew_actor_reply_poll_native(pending, parent),
                CoroStatus::Complete as i32
            );
            assert!(hew_actor_reply_take_cleanup_native(pending).is_null());
            hew_actor_reply_free_native(pending);
            assert_eq!(source.live_bytes(), 0);
            assert_eq!(destination.live_bytes(), 8);
            let mut output = 0_u64;
            assert_eq!(
                super::super::hew_reply_channel_poll_native(channel, 8, (&raw mut output).cast()),
                0
            );
            assert_eq!(output, 123);
            assert_eq!(destination.live_bytes(), 0);
            super::super::super::hew_reply_channel_free(channel);
            crate::coro_state::hew_coro_state_free(parent);
        }
    }

    #[test]
    fn direct_reply_handles_sender_and_receiver_quota_refusal() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, wake) = Readiness::new();
        // SAFETY: fixture owns channel, accounts, and reply slots.
        unsafe {
            // Receiver quota refusal returns cleanup cursor via out_cleanup.
            let small_dest = ValueOwner::new(Some(7));
            let channel =
                crate::owned_value_budget::with_value_owner(&Some(small_dest.clone()), || {
                    super::super::hew_reply_channel_new_native(
                        wake.descriptor(),
                        None,
                        None,
                        &raw const SCALAR,
                    )
                });
            super::super::super::hew_reply_channel_retain(channel);
            {
                let _context = TestExecutionContext::install(HewExecutionContext {
                    reply_channel: channel.cast(),
                    ..HewExecutionContext::default()
                });
                let mut value = 99_u64;
                let mut status = -1;
                let mut cleanup = ptr::null_mut();
                let pending = hew_actor_reply_direct_native(
                    (&raw mut value).cast(),
                    &raw const SCALAR,
                    &raw mut status,
                    &raw mut cleanup,
                );
                assert!(pending.is_null());
                assert_eq!(status, 0);
                assert!(!cleanup.is_null());
                crate::release_walker::hew_release_sync(cleanup);
            }
            assert_eq!(
                super::super::hew_reply_channel_status_native(channel, 8),
                -1
            );
            assert_eq!(small_dest.live_bytes(), 0);
            super::super::super::hew_reply_channel_free(channel);

            // Sender quota refusal fails preflight without consuming channel.
            let tiny_sender = ValueOwner::new(Some(4));
            let channel = super::super::hew_reply_channel_new_native(
                wake.descriptor(),
                None,
                None,
                &raw const SCALAR,
            );
            super::super::super::hew_reply_channel_retain(channel);
            {
                let _context = TestExecutionContext::install(HewExecutionContext {
                    reply_channel: channel.cast(),
                    ..HewExecutionContext::default()
                });
                let mut value = 99_u64;
                let mut status = 0;
                let mut cleanup = ptr::null_mut();
                let pending =
                    crate::owned_value_budget::with_value_owner(&Some(tiny_sender.clone()), || {
                        hew_actor_reply_direct_native(
                            (&raw mut value).cast(),
                            &raw const SCALAR,
                            &raw mut status,
                            &raw mut cleanup,
                        )
                    });
                assert!(pending.is_null());
                assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
                assert!(cleanup.is_null());
            }
            // Sender reference was not consumed on preflight refusal.
            super::super::super::hew_reply_channel_free(channel);
            super::super::super::hew_reply_channel_free(channel);
        }
    }
}
