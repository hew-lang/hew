//! Target-neutral owned mailbox envelope representation and lifecycle.
//!
//! Native and WASM mailboxes deliberately keep different queue and scheduling
//! implementations. The payload envelope, however, is ABI-identical and has
//! one lifecycle, so this module is its sole implementation authority.

use std::cell::UnsafeCell;
use std::ffi::c_void;
use std::mem::MaybeUninit;
use std::ptr;
use std::sync::atomic::{AtomicU32, Ordering};

use crate::lifetime::local_handles::HewLocalPidId;
use crate::mailbox_header::header_validate;

/// Maximum wrapper/payload size stored inline inside [`HewMsgEnvelope`] without
/// a separate sized-block heap allocation.
pub const INLINE_PAYLOAD_CAP: usize = 64;

/// 16-byte-aligned inline small-buffer seat inside [`HewMsgEnvelope`].
#[repr(C, align(16))]
pub struct InlinePayloadBuf(pub UnsafeCell<[MaybeUninit<u8>; INLINE_PAYLOAD_CAP]>);

impl std::fmt::Debug for InlinePayloadBuf {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("InlinePayloadBuf").finish_non_exhaustive()
    }
}

/// Drop glue invoked once, before the envelope releases its payload allocation.
pub type HewMsgEnvelopeDropFn = unsafe extern "C" fn(*mut c_void);

/// Typed cleanup supplied by a message producer at admission.
#[derive(Clone, Copy)]
pub(crate) struct IngressDrop {
    pub message: i32,
    pub callback: unsafe extern "C" fn(i32, *mut c_void, usize),
}

/// Owned container for an actor message payload. One owner holds it at a time:
/// the sender until admission, then the queued node, then the receiver.
#[repr(align(16))]
pub struct HewMsgEnvelope {
    /// Envelope contract bits; see [`crate::mailbox_header`].
    pub header_bits: AtomicU32,
    /// Borrowed/owned payload bytes (points to `inline_payload` when `payload_is_inline`).
    pub payload: *mut c_void,
    /// Size of `payload` in bytes.
    pub payload_size: usize,
    /// Optional typed destructor run before the payload allocation is freed.
    pub drop_glue: Option<HewMsgEnvelopeDropFn>,
    /// Checked consuming destructor for native payloads that may run user code.
    pub release_start: Option<hew_cabi::value::HewValueReleaseStart>,
    /// Exact receiver owning an admitted native payload, whose cleanup accounting
    /// keeps it live; invalid before admission.
    pub release_actor: HewLocalPidId,
    /// Queued ask sender reference retired after its payload finishes cleanup.
    pub release_reply: *mut c_void,
    /// One-shot start/loss claim, attached only after the timer releases its payload.
    pub(crate) timer: Option<crate::timer_actor::Delivery>,
    /// Undelivered payload or lifecycle cleanup, consumed at dispatch entry.
    pub(crate) ingress_drop: Option<IngressDrop>,
    /// The same immutable request state retained by its optional reply owner.
    pub(crate) request: Option<std::sync::Arc<crate::request_state::RequestState>>,
    pub(crate) delivery: crate::call_metadata::DeliveryContext,
    pub(crate) sent: crate::edges::Sent,
    /// Canonical typed wrapper metadata, when supplied by a checked producer.
    pub(crate) layout: *const hew_cabi::value::HewValueLayout,
    pub(crate) value_owner: Option<crate::owned_value_budget::ValueOwner>,
    pub(crate) transfer: Option<Box<EnvelopeTransfer>>,
    pub(crate) transfer_waker: Option<crate::wake::OwnedWaker>,
    code: Option<crate::code_owner::CodeRoot>,
    /// True once dispatch handed the payload's slots to the handler's frame.
    /// Frame slots are outside the budget; only the payload's descendants
    /// stay charged to their owner.
    pub(crate) slots_released: bool,
    /// True when `payload` points into `inline_payload` rather than a heap block.
    pub(crate) payload_is_inline: bool,
    /// Inline SBO storage for `<= 64B` message wrappers and raw payloads.
    pub(crate) inline_payload: InlinePayloadBuf,
    /// The mailbox queue node that carries this message while it is queued.
    pub(crate) embedded_node: UnsafeCell<MaybeUninit<crate::mailbox::HewMsgNode>>,
}

#[derive(Debug)]
pub(crate) struct EnvelopeTransfer {
    pub(crate) target: crate::lifetime::live_actors::ActorIncarnation,
    pub(crate) value: crate::owned_value_budget::transfer::ValueTransfer,
}

/// The actual typed payload allocation, excluding envelope and RC metadata.
/// # Safety
/// The caller pins this unpublished or exclusively retained envelope.
pub(crate) unsafe extern "C" fn visit_managed(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the synchronous walk retains this exact envelope and its descriptor.
    unsafe {
        let envelope = &*slot.cast::<HewMsgEnvelope>();
        if envelope.payload.is_null() || envelope.layout.is_null() {
            return 0;
        }
        let layout = &*envelope.layout;
        if envelope.slots_released {
            return hew_cabi::managed::visit_value(layout, envelope.payload, visitor);
        }
        let bytes = match crate::owned_value_budget::visit::slot_bytes(layout) {
            Ok(bytes) => bytes,
            Err(status) => return status,
        };
        match crate::owned_value_budget::visit::storage(visitor, envelope.payload, bytes) {
            hew_cabi::managed::DESCEND => {
                hew_cabi::managed::visit_value(layout, envelope.payload, visitor)
            }
            hew_cabi::managed::SKIP_DESCENDANTS => 0,
            failure => failure,
        }
    }
}

static ENVELOPE_MANAGED: hew_cabi::managed::HewManagedValueDescriptor =
    hew_cabi::managed::HewManagedValueDescriptor {
        slot_bytes: 0,
        visit: Some(visit_managed),
    };
pub(crate) static ENVELOPE_LAYOUT: hew_cabi::value::HewValueLayout =
    hew_cabi::value::HewValueLayout {
        size: size_of::<HewMsgEnvelope>(),
        align: align_of::<HewMsgEnvelope>(),
        ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
        release_flags: 0,
        clone_fn: None,
        drop_fn: None,
        release_start: None,
        managed: &raw const ENVELOPE_MANAGED,
        code_owner: ptr::null(),
    };

impl std::fmt::Debug for HewMsgEnvelope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewMsgEnvelope")
            .field("header_bits", &self.header_bits.load(Ordering::Relaxed))
            .field("payload", &self.payload)
            .field("payload_size", &self.payload_size)
            .field("payload_is_inline", &self.payload_is_inline)
            .field("drop_glue_set", &self.drop_glue.is_some())
            .finish_non_exhaustive()
    }
}

// SAFETY: the envelope has one owner at a time, and ownership moves between
// threads only with the message that carries it.
unsafe impl Send for HewMsgEnvelope {}
// SAFETY: see the `Send` implementation above.
unsafe impl Sync for HewMsgEnvelope {}

/// Target mailbox allocator for one envelope's storage, retained as an
/// argument so target test hooks and allocation policies remain owned by
/// their respective mailbox modules.
pub type EnvelopeAlloc = fn() -> *mut HewMsgEnvelope;

const ENVELOPE_STORAGE: std::alloc::Layout = std::alloc::Layout::new::<HewMsgEnvelope>();

/// Released envelopes each thread keeps for reuse.
const ENVELOPE_POOL_DEPTH: u32 = 128;

/// Senders make envelopes and the receiving worker releases them.
static ENVELOPE_DEPOT: crate::util::Depot = crate::util::Depot::new();

std::thread_local! {
    static ENVELOPE_POOL: crate::util::TlsPool = const {
        crate::util::TlsPool::sharing(ENVELOPE_STORAGE, ENVELOPE_POOL_DEPTH, &ENVELOPE_DEPOT)
    };
}

/// Storage for one envelope, or null when the allocator refuses.
pub(crate) fn allocate_storage() -> *mut HewMsgEnvelope {
    crate::util::alloc_block(&ENVELOPE_POOL, |pool| pool, ENVELOPE_STORAGE).cast()
}

/// Allocate an envelope that owns `payload`.
///
/// # Safety
///
/// `payload` must be a sized-block allocation from the sized-block allocator
/// (or null for a zero-sized payload). Ownership transfers to the returned
/// envelope.
pub unsafe fn new(
    payload: *mut c_void,
    payload_size: usize,
    drop_glue: Option<HewMsgEnvelopeDropFn>,
    allocate: EnvelopeAlloc,
) -> *mut HewMsgEnvelope {
    let env = allocate();
    if env.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: `env` is a fresh allocation with suitable size and alignment;
    // `inline_payload` and `embedded_node` remain `MaybeUninit`.
    unsafe {
        ptr::write(&raw mut (*env).header_bits, AtomicU32::new(0));
        (*env).payload = payload;
        (*env).payload_size = payload_size;
        (*env).drop_glue = drop_glue;
        (*env).release_start = None;
        (*env).release_actor = HewLocalPidId::INVALID;
        (*env).release_reply = ptr::null_mut();
        ptr::write(&raw mut (*env).timer, None);
        (*env).ingress_drop = None;
        ptr::write(&raw mut (*env).request, None);
        ptr::write(
            &raw mut (*env).delivery,
            crate::call_metadata::DeliveryContext::default(),
        );
        (*env).sent = crate::edges::Sent::default();
        (*env).layout = ptr::null();
        ptr::write(&raw mut (*env).value_owner, None);
        ptr::write(&raw mut (*env).transfer, None);
        ptr::write(&raw mut (*env).transfer_waker, None);
        ptr::write(&raw mut (*env).code, None);
        (*env).slots_released = false;
        (*env).payload_is_inline = false;
    }
    env
}

/// Allocate an envelope copying `payload_size` bytes from `src` directly into
/// [`HewMsgEnvelope::inline_payload`] when `payload_size <= INLINE_PAYLOAD_CAP`,
/// falling back to a sized-block heap buffer for larger payloads.
///
/// When `src` is null and `payload_size == 0`, `payload` remains null.
///
/// # Safety
/// `src` must be null (only when `payload_size == 0`) or point to at least
/// `payload_size` readable bytes for the duration of this call.
pub unsafe fn new_inline(
    src: *const c_void,
    payload_size: usize,
    drop_glue: Option<HewMsgEnvelopeDropFn>,
    allocate: EnvelopeAlloc,
) -> *mut HewMsgEnvelope {
    if src.is_null() && payload_size > 0 {
        return ptr::null_mut();
    }
    if payload_size > INLINE_PAYLOAD_CAP {
        let payload = crate::mem::buf_try_alloc(payload_size); // ALLOCATOR-PAIRING: GlobalAlloc
        if payload.is_null() {
            return ptr::null_mut();
        }
        // SAFETY: `src` and `payload` are valid non-overlapping buffers of `payload_size` bytes.
        unsafe {
            ptr::copy_nonoverlapping(src.cast::<u8>(), payload.cast::<u8>(), payload_size);
        }
        // SAFETY: `payload` is a fresh sized-block allocation.
        let env = unsafe { new(payload, payload_size, drop_glue, allocate) };
        if env.is_null() {
            // SAFETY: envelope allocation failed before taking ownership of `payload`.
            unsafe { crate::mem::buf_free(payload) }; // ALLOCATOR-PAIRING: GlobalAlloc
        }
        return env;
    }
    // SAFETY: initializes envelope header with null external payload first.
    let env = unsafe { new(ptr::null_mut(), payload_size, drop_glue, allocate) };
    if env.is_null() {
        return ptr::null_mut();
    }
    if !src.is_null() {
        // SAFETY: `env` is uniquely owned and `payload_size <= INLINE_PAYLOAD_CAP`.
        unsafe {
            let dst = (*env).inline_payload.0.get().cast::<u8>();
            if payload_size > 0 {
                ptr::copy_nonoverlapping(src.cast::<u8>(), dst, payload_size);
            }
            (*env).payload = dst.cast::<c_void>();
            (*env).payload_is_inline = true;
        }
    }
    env
}

/// Free an unpublished shallow envelope (and any external heap wrapper) while
/// leaving all typed payload fields owned by the caller.
///
/// # Safety
/// `env` must be null or an unpublished envelope whose typed fields were never
/// consumed by a receiver.
pub(crate) unsafe fn discard_unpublished_shallow(env: *mut HewMsgEnvelope) {
    if env.is_null() {
        return;
    }
    // SAFETY: caller guarantees exclusive unpublished ownership and retains fields.
    unsafe {
        // Cancelling a pending transfer walks its payload to release provider
        // gates. Keep both inline and allocated wrappers live through that walk.
        (*env).transfer.take();
        if !(*env).payload_is_inline && !(*env).payload.is_null() {
            crate::mem::buf_free((*env).payload); // ALLOCATOR-PAIRING: GlobalAlloc
        }
        free_allocation(env); // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Reserve an actor-owned wrapper before source fields are consumed. Failure
/// leaves both the shallow wrapper allocation and its fields with the caller.
/// # Safety
/// Payload and descriptor are the checked compiler's exact initialized wrapper.
pub(crate) unsafe fn seal_checked(
    payload: *mut c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    release: Option<hew_cabi::value::HewValueReleaseStart>,
    layout: *const hew_cabi::value::HewValueLayout,
    waker: *const crate::wake::HewWaker,
) -> Result<*mut HewMsgEnvelope, i32> {
    // SAFETY: the source lends its initialized wrapper until sealing commits.
    unsafe {
        let owner = crate::owned_value_budget::current_owner();
        let width = if owner.is_some() && !payload.is_null() {
            let layout = layout.as_ref().ok_or(hew_cabi::managed::UNDESCRIBED)?;
            crate::owned_value_budget::visit::slot_bytes(layout)?
        } else {
            0
        };
        let reservation = owner
            .as_ref()
            .map(|owner| owner.reserve_new(width))
            .transpose()
            .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)?;
        let envelope = crate::mailbox::hew_msg_envelope_new(payload, size, Some(drop_payload));
        if envelope.is_null() {
            return Err(hew_cabi::managed::HEAP_EXCEEDED);
        }
        (*envelope).release_start = release;
        set_layout(envelope, layout);
        (*envelope).transfer_waker =
            (!waker.is_null()).then(|| crate::wake::OwnedWaker::retain(&*waker));
        if let Some(reservation) = reservation {
            if let Err(status) = reservation.commit_value(&ENVELOPE_LAYOUT, envelope.cast()) {
                free_allocation(envelope);
                return Err(status);
            }
            if !payload.is_null() {
                owner
                    .as_ref()
                    .unwrap()
                    .release_value(&*layout, payload)
                    .unwrap_or_else(|_| std::process::abort());
            }
        }
        (*envelope).value_owner = owner;
        Ok(envelope)
    }
}

/// Inline-SBO variant of [`seal_checked`] copying `size` bytes from caller stack
/// storage `src` directly into the envelope's inline buffer. Failure leaves all
/// typed fields with the caller without requiring a separate wrapper free.
///
/// # Safety
/// `src` points to `size` initialized wrapper bytes matching `layout`.
pub(crate) unsafe fn seal_checked_inline(
    src: *const c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    release: Option<hew_cabi::value::HewValueReleaseStart>,
    layout: *const hew_cabi::value::HewValueLayout,
    waker: *const crate::wake::HewWaker,
) -> Result<*mut HewMsgEnvelope, i32> {
    // SAFETY: the source lends its initialized stack wrapper until sealing commits.
    unsafe {
        let owner = crate::owned_value_budget::current_owner();
        let width = if owner.is_some() && !src.is_null() {
            let layout = layout.as_ref().ok_or(hew_cabi::managed::UNDESCRIBED)?;
            crate::owned_value_budget::visit::slot_bytes(layout)?
        } else {
            0
        };
        let reservation = owner
            .as_ref()
            .map(|owner| owner.reserve_new(width))
            .transpose()
            .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)?;
        let envelope = crate::mailbox::hew_msg_envelope_new_inline(src, size, Some(drop_payload));
        if envelope.is_null() {
            return Err(hew_cabi::managed::HEAP_EXCEEDED);
        }
        (*envelope).release_start = release;
        set_layout(envelope, layout);
        (*envelope).transfer_waker =
            (!waker.is_null()).then(|| crate::wake::OwnedWaker::retain(&*waker));
        if let Some(reservation) = reservation {
            if let Err(status) = reservation.commit_value(&ENVELOPE_LAYOUT, envelope.cast()) {
                discard_unpublished_shallow(envelope);
                return Err(status);
            }
            if !src.is_null() {
                owner
                    .as_ref()
                    .unwrap()
                    .release_value(&*layout, src)
                    .unwrap_or_else(|_| std::process::abort());
            }
        }
        (*envelope).value_owner = owner;
        Ok(envelope)
    }
}

/// Return the shallow wrapper's fields to the original source message. Their
/// descendants stay owned; only this now-empty envelope allocation is retired.
/// # Safety
/// No admission committed, and the caller resumes ownership of every field.
pub(crate) unsafe fn return_fields(env: *mut HewMsgEnvelope) {
    // SAFETY: no receiver observed this unique wrapper or its typed fields.
    unsafe {
        (*env).transfer.take();
        if let Some(owner) = &(*env).value_owner {
            let bytes = crate::owned_value_budget::visit::slot_bytes(&*(*env).layout)
                .unwrap_or_else(|_| std::process::abort());
            owner.release_backing((*env).payload, bytes);
        }
        discard_unpublished_shallow(env);
    }
}

/// Hand the payload's slots to the handler about to run. They become frame
/// slots, which the budget does not charge, so their admission charge ends
/// here. The payload's descendants stay charged until their owners end, and
/// final release then frees the slot storage without a second refund.
/// # Safety
/// The dispatching worker exclusively owns this admitted envelope.
pub(crate) unsafe fn release_slots_at_dispatch(env: *mut HewMsgEnvelope) {
    // SAFETY: dispatch owns the envelope and its retained descriptor.
    unsafe {
        let Some(layout) = (*env).layout.as_ref() else {
            return;
        };
        if (*env).payload.is_null() || (*env).slots_released {
            return;
        }
        (*env).slots_released = true;
        if let Some(owner) = &(*env).value_owner {
            let bytes = crate::owned_value_budget::visit::slot_bytes(layout)
                .unwrap_or_else(|_| std::process::abort());
            owner.release_backing((*env).payload, bytes);
        }
    }
}

/// The release step that retires a described payload's slot storage, refunding
/// its admission charge unless dispatch already ended it.
/// # Safety
/// The envelope is exclusive and carries a layout.
unsafe fn payload_backing(
    env: *const HewMsgEnvelope,
    free: unsafe fn(*mut c_void),
) -> crate::release_walker::ReleaseItem {
    // SAFETY: the caller retains the envelope and its descriptor.
    unsafe {
        let pointer = (*env).payload;
        if (*env).slots_released {
            return crate::release_walker::ReleaseItem::Storage {
                owner: pointer,
                free,
            };
        }
        let bytes = if (*env).value_owner.is_some() {
            crate::owned_value_budget::visit::slot_bytes(&*(*env).layout)
                .unwrap_or_else(|_| std::process::abort())
        } else {
            0
        };
        crate::release_walker::ReleaseItem::ManagedBacking {
            pointer,
            bytes,
            free,
        }
    }
}

/// Preserve canonical payload capacity until its children finish authored close.
/// Returns `(cursor, free_env_now)`. When `free_env_now` is `false`, `env` owns
/// inline payload storage and will be freed by the cursor after value cleanup.
unsafe fn payload_cursor(
    env: *mut HewMsgEnvelope,
) -> (*mut crate::release_walker::HewReleaseCursor, bool) {
    unsafe fn free_payload(payload: *mut c_void) {
        // SAFETY: the cursor owns this original sized-block allocation.
        unsafe {
            crate::mem::buf_free(payload);
        }
    }
    unsafe fn free_inline_envelope(payload: *mut c_void) {
        // SAFETY: `payload` points to `(*env).inline_payload` of an exclusively
        // owned `HewMsgEnvelope` whose `Value` release item has completed.
        unsafe {
            let env = payload
                .byte_sub(std::mem::offset_of!(HewMsgEnvelope, inline_payload))
                .cast::<HewMsgEnvelope>();
            free_allocation(env);
        }
    }
    // SAFETY: the unique envelope transfers initialized payload storage to the cursor.
    unsafe {
        if (*env).payload_is_inline {
            if let Some(state) = (*env).request.take() {
                state.withdraw();
            }
            (*env).transfer_waker = None;
            let payload = (*env).payload;
            let payload_size = (*env).payload_size;
            let release_start = (*env).release_start;
            let value_owner = (*env).value_owner.clone();
            if let Some(layout) = (*env).layout.as_ref().copied() {
                let cursor = crate::release_walker::HewReleaseCursor::new(vec![
                    payload_backing(env, free_inline_envelope),
                    crate::release_walker::ReleaseItem::Value {
                        slot: payload,
                        layout,
                    },
                ]);
                (*cursor).set_value_owner(value_owner);
                return (cursor, false);
            }
            let cursor = crate::release_walker::HewReleaseCursor::payload(
                payload,
                payload_size,
                release_start.expect("selected payload release"),
                false,
            );
            crate::release_walker::HewReleaseCursor::after(
                cursor,
                crate::release_walker::ReleaseItem::Storage {
                    owner: payload,
                    free: free_inline_envelope,
                },
            );
            return (cursor, false);
        }

        let envelope = &*env;
        let cursor = if let Some(layout) = envelope.layout.as_ref() {
            let cursor = crate::release_walker::HewReleaseCursor::new(vec![
                payload_backing(env, free_payload),
                crate::release_walker::ReleaseItem::Value {
                    slot: envelope.payload,
                    layout: *layout,
                },
            ]);
            (*cursor).set_value_owner(envelope.value_owner.clone());
            cursor
        } else {
            crate::release_walker::HewReleaseCursor::payload(
                envelope.payload,
                envelope.payload_size,
                envelope.release_start.expect("selected payload release"),
                true,
            )
        };
        (cursor, true)
    }
}

/// Attach the checked producer's canonical metadata before publication.
/// # Safety
/// The envelope is unpublished and the layout remains live through acquisition.
pub(crate) unsafe fn set_layout(
    env: *mut HewMsgEnvelope,
    layout: *const hew_cabi::value::HewValueLayout,
) {
    // SAFETY: the fresh envelope is uniquely owned; null denotes a static foreign producer.
    unsafe {
        if let Some(layout_ref) = layout.as_ref() {
            assert_eq!((*env).payload_size, layout_ref.size);
            assert!((*env).layout.is_null());
            (*env).code = Some(crate::code_owner::CodeRoot::acquire(layout_ref.code_owner));
            (*env).layout = layout;
            (*env).release_start = layout_ref.release_start;
        }
    }
}

/// Transfer code ownership with detached cleanup, after all generated callbacks.
unsafe fn transfer_code(
    env: *mut HewMsgEnvelope,
    cursor: *mut crate::release_walker::HewReleaseCursor,
) {
    // SAFETY: the unique envelope transfers its root to its fresh consuming cursor.
    unsafe {
        if let Some(code) = (*env).code.take() {
            crate::release_walker::HewReleaseCursor::after(
                cursor,
                crate::release_walker::ReleaseItem::CodeRoot(code),
            );
        }
    }
}

/// Free envelope storage after its payload and timer owners have been settled.
/// This runs Rust field destruction, including the shared request-state Arc.
/// # Safety
/// The envelope is exclusive; its payload storage is independently retired and
/// its one-shot timer has already been taken or was never attached.
pub(crate) unsafe fn free_allocation(env: *mut HewMsgEnvelope) {
    // SAFETY: the caller owns this initialized envelope allocation exclusively.
    unsafe {
        debug_assert!(
            (*env).timer.is_none(),
            "timer claim must settle before envelope retirement"
        );
        if let Some(state) = &(*env).request {
            state.withdraw();
        }
        ptr::drop_in_place(env);
        crate::util::free_block(&ENVELOPE_POOL, |pool| pool, env.cast(), ENVELOPE_STORAGE);
    }
}

/// Release the envelope, destroying its payload and the envelope itself.
///
/// # Safety
///
/// `env` must be null or a live envelope the caller owns.
/// # Panics
/// Panics if a native payload no longer has its registered receiver cleanup owner.
pub unsafe fn release(env: *mut HewMsgEnvelope) {
    if env.is_null() {
        return;
    }
    // SAFETY: the caller transfers its owned, live envelope.
    unsafe {
        // Refuse a corrupt header before any owner is consumed.
        header_validate((*env).header_bits.load(Ordering::Acquire));
        (*env).transfer.take();
        drop((*env).timer.take());
        if (*env).release_start.is_some() {
            let (cursor, free_env_now) = payload_cursor(env);
            transfer_code(env, cursor);
            if !(*env).release_reply.is_null() {
                unsafe fn retire_reply(reply: *mut c_void) {
                    // SAFETY: the cursor owns the queued sender reference.
                    unsafe {
                        crate::reply_channel::hew_reply_channel_retire_orphaned_ask_sender_ref(
                            reply.cast(),
                        );
                    };
                }
                crate::release_walker::HewReleaseCursor::after(
                    cursor,
                    crate::release_walker::ReleaseItem::Storage {
                        owner: (*env).release_reply,
                        free: retire_reply,
                    },
                );
            }
            let Some(pin) = crate::lifetime::live_actors::pin_actor((*env).release_actor) else {
                std::process::abort();
            };
            let actor = pin.actor();
            let native = actor.native.as_ref().expect("native payload owner");
            native.cleanup.enqueue(cursor);
            crate::actor_native::cleanup::wake(actor);
            drop(pin);
            if free_env_now {
                free_allocation(env);
            }
            return;
        }
        if !(*env).payload.is_null() {
            if let Some(drop) = (*env).ingress_drop.take() {
                (drop.callback)(drop.message, (*env).payload, (*env).payload_size);
            }
            if let Some(owner) = &(*env).value_owner {
                owner
                    .release_value(&ENVELOPE_LAYOUT, env.cast())
                    .unwrap_or_else(|_| std::process::abort());
            }
            if let Some(layout) = (*env).layout.as_ref() {
                if layout.drop_fn.is_some() {
                    // The envelope's graph has already been refunded. In
                    // particular, a refused ask runs in the sender's context
                    // while that sender may still own aliases. Drain even
                    // deferred children before restoring the ambient account.
                    crate::owned_value_budget::with_value_owner(&None, || {
                        crate::release_walker::release_now(
                            crate::release_walker::ReleaseItem::Value {
                                slot: (*env).payload,
                                layout: *layout,
                            },
                        );
                    });
                }
            } else if let Some(drop) = (*env).drop_glue {
                drop((*env).payload);
            }
        }
        if !(*env).payload_is_inline && !(*env).payload.is_null() {
            crate::mem::buf_free((*env).payload); // ALLOCATOR-PAIRING: GlobalAlloc
        }
        free_allocation(env); // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Detach an unadmitted native payload for its caller's consuming cleanup.
/// # Safety
/// The caller transfers its envelope; no admitted receiver owns it.
pub(crate) unsafe fn release_cursor(
    env: *mut HewMsgEnvelope,
) -> *mut crate::release_walker::HewReleaseCursor {
    if env.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the caller transfers its live envelope and retains no payload loan.
    unsafe {
        (*env).transfer.take();
        assert_eq!(
            (*env).release_actor,
            HewLocalPidId::INVALID,
            "admitted payload belongs to its receiver"
        );
        if (*env).release_start.is_some() {
            let (cursor, free_env_now) = payload_cursor(env);
            transfer_code(env, cursor);
            if free_env_now {
                free_allocation(env);
            }
            cursor
        } else {
            release(env);
            ptr::null_mut()
        }
    }
}

/// Consume an unadmitted sealed request through its selected release recipe.
/// # Safety
/// The caller transfers its envelope and retains no payload loan.
#[no_mangle]
pub unsafe extern "C" fn hew_msg_envelope_release_begin(
    env: *mut HewMsgEnvelope,
) -> *mut crate::release_walker::HewReleaseCursor {
    // SAFETY: the source owner transfers the unadmitted request.
    unsafe { release_cursor(env) }
}

/// Attach receiver lifetime accounting before publishing a native payload.
/// # Safety
/// The envelope is unpublished and the actor is pinned through admission.
pub(crate) unsafe fn bind_receiver(
    env: *mut HewMsgEnvelope,
    actor: &crate::actor::HewActor,
) -> bool {
    // SAFETY: admission owns this unpublished envelope through the attempt.
    unsafe {
        if (*env).release_start.is_none() {
            return true;
        }
        assert_eq!((*env).release_actor, HewLocalPidId::INVALID);
        let Some(native) = &actor.native else {
            return false;
        };
        if !native.cleanup.register() {
            return false;
        }
        (*env).release_actor = actor.local_pid_id;
        true
    }
}

/// Failed admission leaves the caller's payload independent of receiver close.
/// # Safety
/// Admission still owns the unpublished envelope and pins the same actor.
pub(crate) unsafe fn unbind_receiver(env: *mut HewMsgEnvelope, actor: &crate::actor::HewActor) {
    // SAFETY: failed admission has not published this envelope.
    unsafe {
        if (*env).release_actor == HewLocalPidId::INVALID {
            return;
        }
        assert_eq!((*env).release_actor, actor.local_pid_id);
        (*env).release_actor = HewLocalPidId::INVALID;
        actor
            .native
            .as_ref()
            .expect("native receiver")
            .cleanup
            .retire_without_release();
        crate::actor_native::cleanup::wake(actor);
    }
}

/// Return a read-only borrowed payload pointer, or null for a null envelope.
///
/// # Safety
///
/// `env` must be null or live; the result remains valid while a reference exists.
pub unsafe fn payload_ptr(env: *mut HewMsgEnvelope) -> *mut c_void {
    if env.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the caller guarantees a live envelope.
    unsafe { (*env).payload }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::mailbox_header::HEW_MSG_ENVELOPE_MUST_BE_ZERO_MASK;
    use std::panic::{catch_unwind, AssertUnwindSafe};
    use std::sync::atomic::AtomicUsize;

    static DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn drop_probe(_payload: *mut c_void) {
        DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    fn payload(bytes: &[u8]) -> *mut c_void {
        // SAFETY: the block owns `bytes.len()` writable bytes; the input is a
        // valid slice of that length.
        unsafe {
            let allocation = crate::mem::buf_try_alloc(bytes.len()); // ALLOCATOR-PAIRING: GlobalAlloc
            assert!(!allocation.is_null());
            ptr::copy_nonoverlapping(bytes.as_ptr(), allocation.cast::<u8>(), bytes.len());
            allocation
        }
    }

    #[test]
    fn checked_seal_refusal_preserves_source_fields_and_exact_payload_charge() {
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: each branch owns one initialized string and its shallow wrapper.
        unsafe {
            for limit in [13, 14] {
                let owner = crate::owned_value_budget::ValueOwner::new(Some(limit));
                let text = hew_cabi::string::string_from_str("retain");
                let payload = crate::mem::buf_try_alloc(size_of_val(&text)); // ALLOCATOR-PAIRING: GlobalAlloc
                payload
                    .cast::<*mut hew_cabi::string::HewString>()
                    .write(text);
                owner.acquire_value(layout, payload).unwrap().commit();
                let sealed =
                    crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                        seal_checked(payload, layout.size, drop_probe, None, layout, ptr::null())
                    });
                if limit == 13 {
                    assert!(matches!(sealed, Err(hew_cabi::managed::HEAP_EXCEEDED)));
                    assert_eq!(
                        payload.cast::<*mut hew_cabi::string::HewString>().read(),
                        text
                    );
                    assert_eq!(owner.live_bytes(), 6);
                    owner.release_value(layout, payload).unwrap();
                    hew_cabi::string::string_release(text);
                    crate::mem::buf_free(payload);
                } else {
                    let env = sealed.unwrap();
                    assert_eq!(owner.live_bytes(), 14);
                    release(env);
                    assert_eq!(owner.live_bytes(), 0);
                }
            }
        }
    }

    #[test]
    fn inline_sbo_sealing_and_release_preserve_alignment_and_budget() {
        let _serial = crate::runtime_test_guard();
        DROP_COUNT.store(0, Ordering::SeqCst);
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: stack wrapper owns one initialized HewString across seal_checked_inline.
        unsafe {
            for limit in [13, 14] {
                let owner = crate::owned_value_budget::ValueOwner::new(Some(limit));
                let text = hew_cabi::string::string_from_str("retain");
                let mut stack_slot: *mut hew_cabi::string::HewString = text;
                owner
                    .acquire_value(layout, (&raw mut stack_slot).cast())
                    .unwrap()
                    .commit();
                let sealed =
                    crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                        seal_checked_inline(
                            (&raw const stack_slot).cast(),
                            layout.size,
                            drop_probe,
                            None,
                            layout,
                            ptr::null(),
                        )
                    });
                if limit == 13 {
                    assert!(matches!(sealed, Err(hew_cabi::managed::HEAP_EXCEEDED)));
                    assert_eq!(stack_slot, text);
                    assert_eq!(owner.live_bytes(), 6);
                    owner
                        .release_value(layout, (&raw const stack_slot).cast())
                        .unwrap();
                    hew_cabi::string::string_release(text);
                } else {
                    let env = sealed.unwrap();
                    assert!((*env).payload_is_inline);
                    assert_eq!(((*env).payload as usize) % 16, 0);
                    assert_eq!(owner.live_bytes(), 14);
                    release(env);
                    assert_eq!(owner.live_bytes(), 0);
                }
            }
        }
    }

    #[test]
    fn unadmitted_payload_releases_only_its_own_account_edge() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        // SAFETY: the envelope and the sender own independent references to
        // the same initialized string, each released once through its layout.
        unsafe {
            for inline in [true, false] {
                for charged in [true, false] {
                    let owner = ValueOwner::new(Some(14));
                    let retained = hew_cabi::string::string_from_str("shared");
                    let slot = (&raw const retained).cast();
                    owner.acquire_value(layout, slot).unwrap().commit();
                    let request = crate::string::hew_string_clone(retained);
                    if charged {
                        owner.acquire_value(layout, slot).unwrap().commit();
                    }
                    let envelope = with_value_owner(&charged.then(|| owner.clone()), || {
                        if inline {
                            seal_checked_inline(
                                (&raw const request).cast(),
                                layout.size,
                                drop_probe,
                                None,
                                layout,
                                ptr::null(),
                            )
                        } else {
                            let wrapper = crate::mem::buf_try_alloc(layout.size);
                            assert!(!wrapper.is_null());
                            wrapper
                                .cast::<*mut hew_cabi::string::HewString>()
                                .write(request);
                            seal_checked(
                                wrapper,
                                layout.size,
                                drop_probe,
                                None,
                                layout,
                                ptr::null(),
                            )
                        }
                    })
                    .unwrap();
                    assert_eq!(owner.live_bytes(), if charged { 14 } else { 6 });
                    with_value_owner(&Some(owner.clone()), || {
                        assert!(release_cursor(envelope).is_null());
                        assert_eq!(owner.live_bytes(), 6);
                        crate::string::hew_string_drop_managed(retained);
                    });
                    assert_eq!(owner.live_bytes(), 0);
                }
            }
        }
    }

    #[test]
    fn null_payload_is_borrowable_and_never_calls_drop_glue() {
        let _serial = crate::runtime_test_guard();
        DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: the test owns the null-payload envelope.
        unsafe {
            let env = new(ptr::null_mut(), 0, Some(drop_probe), allocate_storage);
            assert!(!env.is_null());
            assert!(payload_ptr(env).is_null());
            release(env);
        }
        assert_eq!(DROP_COUNT.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn final_release_runs_drop_glue_exactly_once() {
        let _serial = crate::runtime_test_guard();
        DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: the test owns the payload and its envelope.
        unsafe {
            let env = new(payload(b"drop"), 4, Some(drop_probe), allocate_storage);
            release(env);
        }
        assert_eq!(DROP_COUNT.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn cancelled_request_survives_reply_owner_until_envelope_retirement() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: the test owns both unpublished allocations, then retires the
        // reply owner before claiming and releasing the still-owned envelope.
        unsafe {
            let channel = crate::reply_channel::hew_reply_channel_new();
            crate::reply_channel::configure_native_request(
                channel,
                crate::request_deadline::RequestDeadline::default(),
                crate::platform::host_io::RemoteAdmissionSlot::NONE,
            );
            let env = new(ptr::null_mut(), 0, None, allocate_storage);
            assert!(!env.is_null());
            crate::request_state::bind_reply(env, channel);
            let state = crate::reply_channel::native_request_state(channel).unwrap();
            let lifetime = std::sync::Arc::downgrade(&state);
            drop(state);
            crate::reply_channel::withdraw_native_request(channel);
            crate::reply_channel::hew_reply_channel_free(channel);
            assert!(lifetime.upgrade().is_some());
            assert!(!crate::request_state::claim_message(env, ptr::null_mut()));
            release(env);
            assert!(lifetime.upgrade().is_none());
        }
    }

    #[test]
    fn reserved_bits_refuse_final_release() {
        let _serial = crate::runtime_test_guard();
        // SAFETY: this test restores the live envelope after observing the
        // fail-closed panic so it can release the allocation normally.
        unsafe {
            let env = new(ptr::null_mut(), 0, None, allocate_storage);
            (*env)
                .header_bits
                .store(HEW_MSG_ENVELOPE_MUST_BE_ZERO_MASK, Ordering::SeqCst);
            assert!(catch_unwind(AssertUnwindSafe(|| release(env))).is_err());
            (*env).header_bits.store(0, Ordering::SeqCst);
            release(env);
        }
    }

    #[test]
    fn null_payload_never_calls_ingress_drop() {
        static INGRESS_DROPS: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn count_ingress_drop(_msg: i32, _data: *mut c_void, _size: usize) {
            INGRESS_DROPS.fetch_add(1, Ordering::SeqCst);
        }

        let _serial = crate::runtime_test_guard();
        INGRESS_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: envelope is uniquely owned by this test and carries null payload.
        unsafe {
            let env = new(ptr::null_mut(), 64, None, allocate_storage);
            assert!(!env.is_null());
            (*env).ingress_drop = Some(IngressDrop {
                message: 7,
                callback: count_ingress_drop,
            });
            release(env);
        }
        assert_eq!(INGRESS_DROPS.load(Ordering::SeqCst), 0);
    }
}
