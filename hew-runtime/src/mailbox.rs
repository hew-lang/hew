//! Hew runtime: `mailbox` module.
//!
//! Dual-queue message passing primitive used by actors. Each mailbox has:
//!
//! - A **user message queue** (MPSC) for application-level messages.
//! - A **system message queue** (MPSC) for lifecycle events — always unbounded.
//!
//! Messages are deep-copied on send to ensure actor isolation. Bounded
//! mailboxes apply an overflow policy when capacity is exceeded.
//!
//! The user queue uses a lock-free stable-stub MPSC algorithm for the fast
//! path (unbounded, `DropNew`, `Fail`). Complex overflow policies (`Block`,
//! `DropOld`, `Coalesce`) fall back to a `Mutex`-protected `VecDeque` since
//! they require queue traversal or blocking.
//!
//! System messages use a separate lock-free MPSC queue.

#[path = "mailbox_native.rs"]
pub(crate) mod native;

use crate::util::{CondvarExt, MutexExt};
#[cfg(test)]
use std::cell::Cell;
use std::cell::UnsafeCell;
use std::collections::VecDeque;
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicI32, AtomicI64, AtomicPtr, AtomicUsize, Ordering};
use std::sync::atomic::{AtomicU64, AtomicU8};
use std::sync::{Arc, Condvar, Mutex, Weak};

use crate::internal::types::{HewError, HewOverflowPolicy};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::mailbox_header::{normalize_coalesce_fallback, Origin};
#[cfg(not(target_arch = "wasm32"))]
use crate::read_slot::read_slot_retain;
use crate::read_slot::{hew_read_slot_free, read_slot_deposit_status, HewReadSlot, ReadStatus};
use crate::set_last_error;

/// Messages this process has sent and received. The scheduler reports them as
/// its own counters; the mailbox is what increments them.
pub(crate) static MESSAGES_SENT: crate::util::ShardedCounter = crate::util::ShardedCounter::new();
pub(crate) static MESSAGES_RECEIVED: crate::util::ShardedCounter =
    crate::util::ShardedCounter::new();
use crate::tracing::HewTraceContext;

// Exact ask-node identity ledger for ownership regressions. A queued ask moves
// one retained reply-channel reference into its `HewMsgNode`; recording that
// node-to-channel edge lets tests prove the SAME allocation stays live when a
// terminal reclaim edge is omitted, rather than inferring a leak from time.
// Test-only: no allocation, locking, or global state in production.
#[cfg(test)]
static ACTIVE_ASK_NODES: std::sync::LazyLock<
    crate::lifetime::PoisonSafe<std::collections::HashMap<usize, usize>>,
> = std::sync::LazyLock::new(|| crate::lifetime::PoisonSafe::new(std::collections::HashMap::new()));

#[cfg(test)]
fn track_ask_node_for_test(node: *mut HewMsgNode, reply_channel: *mut c_void) {
    if reply_channel.is_null() {
        return;
    }
    ACTIVE_ASK_NODES.access(|nodes| {
        assert!(
            nodes.insert(node.addr(), reply_channel.addr()).is_none(),
            "new ask node address was already tracked"
        );
    });
}

#[cfg(test)]
fn untrack_ask_node_for_test(node: *mut HewMsgNode) {
    ACTIVE_ASK_NODES.access(|nodes| {
        nodes.remove(&node.addr());
    });
}

#[cfg(test)]
pub(crate) fn ask_node_for_reply_channel_for_test(reply_channel: *mut c_void) -> *mut HewMsgNode {
    ACTIVE_ASK_NODES.access(|nodes| {
        nodes
            .iter()
            .find_map(|(&node, &channel)| (channel == reply_channel.addr()).then_some(node))
            .map_or(ptr::null_mut(), ptr::without_provenance_mut)
    })
}

/// Deterministic producer rendezvous after the MPSC head swap but before the
/// predecessor link is published.
///
/// The queue is deliberately inconsistent at this seam: a consumer observes
/// the new head but cannot yet reach the node from its tail. Targeting the hook
/// by reply-channel or queue identity prevents unrelated concurrent mailbox
/// tests from participating.
#[cfg(test)]
type MpscPostSwapPreLinkHook = (
    usize,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
);

#[cfg(test)]
static MPSC_POST_SWAP_PRE_LINK_HOOK: crate::lifetime::PoisonSafe<Option<MpscPostSwapPreLinkHook>> =
    crate::lifetime::PoisonSafe::new(None);

#[cfg(test)]
static MPSC_SYS_POST_SWAP_PRE_LINK_HOOK: crate::lifetime::PoisonSafe<
    Option<MpscPostSwapPreLinkHook>,
> = crate::lifetime::PoisonSafe::new(None);

#[cfg(test)]
static SYS_COUNT_PUBLICATION_HOOK: crate::lifetime::PoisonSafe<Option<MpscPostSwapPreLinkHook>> =
    crate::lifetime::PoisonSafe::new(None);

#[cfg(test)]
#[derive(Clone, Copy)]
enum UserCountHookTarget {
    Node(usize),
    ReplyChannel(usize),
}

#[cfg(test)]
type UserCountPublicationHook = (
    UserCountHookTarget,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
);

#[cfg(test)]
static USER_COUNT_PUBLICATION_HOOK: crate::lifetime::PoisonSafe<Option<UserCountPublicationHook>> =
    crate::lifetime::PoisonSafe::new(None);

/// One-shot test seam after a blocked sender's readiness is deposited but
/// before its actor incarnation is resolved for wakeup.
#[cfg(test)]
type BlockedSenderPreWakeHook = (u64, fn());

#[cfg(test)]
static BLOCKED_SENDER_PRE_WAKE_HOOK: crate::lifetime::PoisonSafe<Option<BlockedSenderPreWakeHook>> =
    crate::lifetime::PoisonSafe::new(None);

#[cfg(test)]
pub(crate) struct BlockedSenderPreWakeHookGuard;

#[cfg(test)]
impl BlockedSenderPreWakeHookGuard {
    pub(crate) fn install(sender_id: u64, hook: fn()) -> Self {
        BLOCKED_SENDER_PRE_WAKE_HOOK.access(|slot| {
            assert!(slot.is_none(), "blocked-sender wake hook already installed");
            *slot = Some((sender_id, hook));
        });
        Self
    }
}

#[cfg(test)]
impl Drop for BlockedSenderPreWakeHookGuard {
    fn drop(&mut self) {
        BLOCKED_SENDER_PRE_WAKE_HOOK.access(|slot| *slot = None);
    }
}

#[cfg(test)]
fn run_blocked_sender_pre_wake_hook(sender_id: u64) {
    let hook = BLOCKED_SENDER_PRE_WAKE_HOOK.access(|slot| {
        slot.as_ref()
            .is_some_and(|(expected, _)| *expected == sender_id)
            .then(|| slot.take().map(|(_, hook)| hook))
            .flatten()
    });
    if let Some(hook) = hook {
        hook();
    }
}

/// Deterministic rendezvous for a bounded `Block` sender after it has proved
/// the mailbox full while holding `slow_path`, joined `block_wait`, and
/// rechecked closure, but immediately before it releases the queue and
/// atomically releases the predicate mutex in `Condvar::wait`.
///
/// Targeting by mailbox identity keeps unrelated parallel tests out of the
/// rendezvous. The hook is consumed on first use so a spurious wake cannot
/// attempt the same two-party barrier a second time.
#[cfg(test)]
type BlockPreWaitHook = (
    usize,
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
);

#[cfg(test)]
static BLOCK_PRE_WAIT_HOOK: crate::lifetime::PoisonSafe<Option<BlockPreWaitHook>> =
    crate::lifetime::PoisonSafe::new(None);

#[cfg(test)]
pub(crate) struct BlockPreWaitHookGuard;

#[cfg(test)]
impl BlockPreWaitHookGuard {
    pub(crate) fn install(
        mailbox: *mut HewMailbox,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        BLOCK_PRE_WAIT_HOOK.access(|hook| {
            assert!(hook.is_none(), "block pre-wait hook already installed");
            *hook = Some((mailbox.addr(), entered.clone(), release.clone()));
        });
        (Self, entered, release)
    }
}

#[cfg(test)]
impl Drop for BlockPreWaitHookGuard {
    fn drop(&mut self) {
        BLOCK_PRE_WAIT_HOOK.access(|hook| *hook = None);
    }
}

#[cfg(test)]
fn run_block_pre_wait_hook(mailbox: &HewMailbox) {
    let mailbox_addr = std::ptr::from_ref(mailbox).addr();
    let rendezvous = BLOCK_PRE_WAIT_HOOK.access(|hook| {
        if hook
            .as_ref()
            .is_some_and(|(target, _, _)| *target == mailbox_addr)
        {
            hook.take().map(|(_, entered, release)| (entered, release))
        } else {
            None
        }
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
pub(crate) struct SysCountPublicationHookGuard;

#[cfg(test)]
impl SysCountPublicationHookGuard {
    /// Pause system sends to `mailbox` only, so a concurrent test's system
    /// message cannot take the barriers.
    pub(crate) fn install(
        mailbox: &HewMailbox,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        SYS_COUNT_PUBLICATION_HOOK.access(|hook| {
            assert!(hook.is_none(), "system-count hook already installed");
            *hook = Some((
                ptr::from_ref(mailbox).addr(),
                entered.clone(),
                release.clone(),
            ));
        });
        (Self, entered, release)
    }
}

#[cfg(test)]
impl Drop for SysCountPublicationHookGuard {
    fn drop(&mut self) {
        SYS_COUNT_PUBLICATION_HOOK.access(|hook| *hook = None);
    }
}

#[cfg(test)]
fn run_sys_count_publication_hook(mailbox: &HewMailbox) {
    let rendezvous = SYS_COUNT_PUBLICATION_HOOK.access(|hook| {
        hook.as_ref().and_then(|(target, entered, release)| {
            (*target == ptr::from_ref(mailbox).addr()).then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
thread_local! {
    /// Runs once on the receiving thread after it found no system message and
    /// before it takes a user message.
    static RECV_PAST_SYS_HOOK: std::cell::Cell<Option<fn(&HewMailbox)>> =
        const { std::cell::Cell::new(None) };
}

#[cfg(test)]
fn run_recv_past_sys_hook(mailbox: &HewMailbox) {
    if let Some(hook) = RECV_PAST_SYS_HOOK.take() {
        hook(mailbox);
    }
}

#[cfg(test)]
pub(crate) struct UserCountPublicationHookGuard;

#[cfg(test)]
impl UserCountPublicationHookGuard {
    pub(crate) fn install(
        node: *mut HewMsgNode,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        USER_COUNT_PUBLICATION_HOOK.access(|hook| {
            assert!(hook.is_none(), "user-count hook already installed");
            *hook = Some((
                UserCountHookTarget::Node(node.addr()),
                entered.clone(),
                release.clone(),
            ));
        });
        (Self, entered, release)
    }

    pub(crate) fn install_for_reply_channel(
        reply_channel: *mut c_void,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        USER_COUNT_PUBLICATION_HOOK.access(|hook| {
            assert!(hook.is_none(), "user-count hook already installed");
            *hook = Some((
                UserCountHookTarget::ReplyChannel(reply_channel.addr()),
                entered.clone(),
                release.clone(),
            ));
        });
        (Self, entered, release)
    }
}

#[cfg(test)]
impl Drop for UserCountPublicationHookGuard {
    fn drop(&mut self) {
        USER_COUNT_PUBLICATION_HOOK.access(|hook| *hook = None);
    }
}

#[cfg(test)]
fn run_user_count_publication_hook(node: *mut HewMsgNode) {
    // SAFETY: producer owns `node` exclusively before queue publication.
    let reply_channel = unsafe { (*node).reply_channel };
    let rendezvous = USER_COUNT_PUBLICATION_HOOK.access(|hook| {
        hook.as_ref().and_then(|(target, entered, release)| {
            let matched = match *target {
                UserCountHookTarget::Node(addr) => addr == node.addr(),
                UserCountHookTarget::ReplyChannel(addr) => addr == reply_channel.addr(),
            };
            matched.then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
pub(crate) struct MpscPostSwapPreLinkHookGuard {
    system: bool,
}

#[cfg(test)]
impl MpscPostSwapPreLinkHookGuard {
    pub(crate) fn install(
        reply_channel: *mut c_void,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        MPSC_POST_SWAP_PRE_LINK_HOOK.access(|hook| {
            assert!(hook.is_none(), "MPSC delayed-link hook already installed");
            *hook = Some((reply_channel.addr(), entered.clone(), release.clone()));
        });
        (Self { system: false }, entered, release)
    }

    /// Pause pushes onto `mailbox`'s system queue only.
    pub(crate) fn install_system(
        mailbox: &HewMailbox,
    ) -> (
        Self,
        std::sync::Arc<std::sync::Barrier>,
        std::sync::Arc<std::sync::Barrier>,
    ) {
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        MPSC_SYS_POST_SWAP_PRE_LINK_HOOK.access(|hook| {
            assert!(
                hook.is_none(),
                "system MPSC delayed-link hook already installed"
            );
            *hook = Some((
                ptr::from_ref(&mailbox.sys_queue).addr(),
                entered.clone(),
                release.clone(),
            ));
        });
        (Self { system: true }, entered, release)
    }
}

#[cfg(test)]
impl Drop for MpscPostSwapPreLinkHookGuard {
    fn drop(&mut self) {
        if self.system {
            MPSC_SYS_POST_SWAP_PRE_LINK_HOOK.access(|hook| *hook = None);
        } else {
            MPSC_POST_SWAP_PRE_LINK_HOOK.access(|hook| *hook = None);
        }
    }
}

#[cfg(test)]
fn run_mpsc_post_swap_pre_link_hook(queue: &MpscQueue, node: *mut HewMsgNode) {
    // SAFETY: enqueue owns `node` exclusively until it publishes the
    // predecessor link, and the hook only reads the initialized channel field.
    let reply_channel = unsafe { (*node).reply_channel };
    let rendezvous = MPSC_POST_SWAP_PRE_LINK_HOOK.access(|hook| {
        hook.as_ref().and_then(|(target, entered, release)| {
            (*target == reply_channel.addr()).then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = rendezvous {
        entered.wait();
        release.wait();
    }
    // A consumer re-pushing the queue's stub is not the producer under test.
    let producer_node = node != queue.stub_ptr();
    let sys_rendezvous = MPSC_SYS_POST_SWAP_PRE_LINK_HOOK.access(|hook| {
        hook.as_ref().and_then(|(target, entered, release)| {
            (producer_node && *target == ptr::from_ref(queue).addr())
                .then(|| (entered.clone(), release.clone()))
        })
    });
    if let Some((entered, release)) = sys_rendezvous {
        entered.wait();
        release.wait();
    }
}

pub use crate::cow_envelope::{HewMsgEnvelope, HewMsgEnvelopeDropFn};
pub use crate::mailbox_header::HewSysMsg;
pub use crate::mailbox_header::{
    HEW_MSG_ENVELOPE_ALIAS_ACTIVE, HEW_MSG_ENVELOPE_CAPABILITY_TRANSFER, HEW_MSG_ENVELOPE_FORKED,
    HEW_MSG_ENVELOPE_MUST_BE_ZERO_MASK, HEW_MSG_ENVELOPE_RESERVED_GAMMA_A,
    HEW_MSG_ENVELOPE_RESERVED_GAMMA_B,
};

/// Re-export of [`HewOverflowPolicy`] for the public mailbox API.
pub use crate::internal::types::HewOverflowPolicy as OverflowPolicy;

/// Exact typed key equality used by coalescing mailboxes.
pub type HewCoalesceMatchFn = unsafe extern "C" fn(i32, *const c_void, *const c_void) -> i32;
/// Generated typed destructor for one actor message payload.
pub type HewMessageDropFn = unsafe extern "C" fn(i32, *mut c_void, usize);

const SYS_QUEUE_WARN_THRESHOLD: usize = 10_000;

#[cfg(test)]
thread_local! {
    static FAIL_MAILBOX_ALLOC_ON_NTH: Cell<usize> = const { Cell::new(usize::MAX) };
}

#[cfg(test)]
pub(crate) struct MailboxAllocFailureGuard;

#[cfg(test)]
impl Drop for MailboxAllocFailureGuard {
    fn drop(&mut self) {
        FAIL_MAILBOX_ALLOC_ON_NTH.with(|slot| slot.set(usize::MAX));
    }
}

#[cfg(test)]
pub(crate) fn fail_mailbox_alloc_on_nth(n: usize) -> MailboxAllocFailureGuard {
    FAIL_MAILBOX_ALLOC_ON_NTH.with(|slot| slot.set(n));
    MailboxAllocFailureGuard
}

/// Whether an injected allocation failure is still pending on this thread.
///
/// `should_fail_mailbox_alloc` disarms the trap only when it actually fires, so
/// a still-armed trap after a call is proof that the call allocated nothing.
#[cfg(test)]
pub(crate) fn mailbox_alloc_failure_still_armed() -> bool {
    FAIL_MAILBOX_ALLOC_ON_NTH.with(|slot| slot.get() != usize::MAX)
}

#[cfg(test)]
fn should_fail_mailbox_alloc() -> bool {
    FAIL_MAILBOX_ALLOC_ON_NTH.with(|slot| {
        let remaining = slot.get();
        if remaining == usize::MAX {
            return false;
        }
        if remaining == 0 {
            slot.set(usize::MAX);
            return true;
        }
        slot.set(remaining - 1);
        false
    })
}

fn mailbox_malloc(size: usize) -> *mut c_void {
    #[cfg(test)]
    {
        if should_fail_mailbox_alloc() {
            return ptr::null_mut();
        }
    }

    // SAFETY: `size` is forwarded to libc unchanged.
    crate::mem::buf_try_alloc(size)
}

fn mailbox_envelope_alloc() -> *mut HewMsgEnvelope {
    #[cfg(test)]
    {
        if should_fail_mailbox_alloc() {
            return ptr::null_mut();
        }
    }
    crate::cow_envelope::allocate_storage()
}

// ── Message node ────────────────────────────────────────────────────────

/// A single message in a mailbox queue.
///
/// Every message owns one envelope, and its node is that envelope's embedded
/// node: an envelope has one owner and is queued at most once, so queueing
/// allocates nothing and releasing the envelope retires the node. Raw C
/// ingress copies its bytes into an envelope before publication; typed
/// requests transfer their envelope. The `data` fields are borrowed C ABI
/// views and never own allocations.
#[repr(C)]
#[derive(Debug)]
pub struct HewMsgNode {
    /// Intrusive MPSC next-pointer — must be the first field so that
    /// `*mut HewMsgNode` can be cast to/from `*mut MpscNode`.
    pub next: AtomicPtr<HewMsgNode>,
    /// Borrowed payload view for raw C message consumers.
    pub data: *mut c_void,
    /// Size of the borrowed raw C payload view.
    pub data_size: usize,
    /// Optional reply channel for the ask pattern (unused by mailbox).
    pub reply_channel: *mut c_void,
    /// Owned payload envelope; null only on queue stubs and detached nodes.
    pub envelope: *mut HewMsgEnvelope,
    /// Trace context captured when the message was enqueued.
    pub trace_context: HewTraceContext,
    /// Sender identity stamped by the admitting runtime.
    pub caller: crate::actor_caller::HewCallerStamp,
    /// Opaque handle for an associated `HewCancellationToken`.
    /// `CANCEL_TOKEN_NONE (0)` when no token is attached.
    /// Not serialized across nodes; `validate_cross_node_send_params` refuses it.
    pub cancel_token_handle: u64,
    /// Application-defined message type tag.
    pub msg_type: i32,
    /// Completion and stream-start requests must survive mailbox overflow.
    pub obligated: bool,
    /// Payload classification for mailbox envelope routing.
    /// `MailboxPayloadClass::Unit (0)` on all existing allocators (zero-init
    /// backward-compatible). See `crate::mailbox_envelope::MailboxPayloadClass`.
    pub payload_class: u8,
}

const _: () = {
    assert!(std::mem::offset_of!(HewMsgNode, next) == 0);
    #[cfg(not(target_arch = "wasm32"))]
    {
        assert!(
            std::mem::align_of::<HewMsgNode>() >= std::mem::align_of::<crate::mpsc::MpscNode>()
        );
        assert!(
            std::mem::size_of::<AtomicPtr<HewMsgNode>>()
                == std::mem::size_of::<crate::mpsc::MpscNode>()
        );
    }
};

// The envelope representation and lifecycle live in `crate::cow_envelope`.
// This module retains the native allocator and C-ABI null-error policy.

/// Allocate a fresh owned envelope using the native mailbox allocator.
///
/// # Safety
///
/// `payload` must be a sized-block allocation of `payload_size` bytes from
/// the sized-block allocator (or null for zero bytes). Ownership transfers
/// to the returned envelope.
pub unsafe extern "C" fn hew_msg_envelope_new(
    payload: *mut c_void,
    payload_size: usize,
    drop_glue: Option<HewMsgEnvelopeDropFn>,
) -> *mut HewMsgEnvelope {
    // SAFETY: forwarded unchanged to the shared envelope lifecycle.
    unsafe { crate::cow_envelope::new(payload, payload_size, drop_glue, mailbox_envelope_alloc) }
}

/// Allocate a fresh owned envelope copying `payload_size` bytes from `src`
/// into the envelope's 64-byte inline buffer when `payload_size <= 64`.
///
/// # Safety
///
/// `src` must be null (when `payload_size == 0`) or point to at least
/// `payload_size` readable bytes for the duration of this call.
pub unsafe extern "C" fn hew_msg_envelope_new_inline(
    src: *const c_void,
    payload_size: usize,
    drop_glue: Option<HewMsgEnvelopeDropFn>,
) -> *mut HewMsgEnvelope {
    // SAFETY: forwarded unchanged to the shared inline envelope constructor.
    unsafe { crate::cow_envelope::new_inline(src, payload_size, drop_glue, mailbox_envelope_alloc) }
}

/// Release an owned envelope and its payload.
///
/// # Safety
///
/// `env` must be live and owned by the caller.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_msg_envelope_release(env: *mut HewMsgEnvelope) {
    cabi_guard!(env.is_null());
    // SAFETY: the C ABI contract transfers a live, owned envelope.
    unsafe { crate::cow_envelope::release(env) }
}

/// Borrow an envelope payload pointer for read-only access.
///
/// # Safety
///
/// `env` must be null or live. The result remains valid only while the caller
/// owns a reference and must not be used to mutate or free the payload.
pub unsafe extern "C" fn hew_msg_envelope_payload_ptr(env: *mut HewMsgEnvelope) -> *mut c_void {
    cabi_guard!(env.is_null(), ptr::null_mut());
    // SAFETY: a non-null C ABI argument must be a live envelope.
    unsafe { crate::cow_envelope::payload_ptr(env) }
}

/// Allocate a [`HewMsgNode`] via the sized-block allocator, deep-copying `data`.
///
/// # Safety
///
/// `data` must point to at least `data_size` readable bytes, or be null
/// when `data_size` is 0.
unsafe fn msg_node_alloc(
    msg_type: i32,
    data: *const c_void,
    data_size: usize,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
    drop_payload: Option<HewMessageDropFn>,
) -> *mut HewMsgNode {
    // Forward the producer's trace, or start a root for an external send.
    // SAFETY: forwards the caller's `data`/`data_size`/`reply_channel` contract.
    unsafe {
        let node = msg_node_alloc_with_trace(
            msg_type,
            data,
            data_size,
            reply_channel,
            crate::tracing::for_send(),
            caller,
        );
        if !node.is_null() {
            (*(*node).envelope).ingress_drop =
                drop_payload.map(|callback| crate::cow_envelope::IngressDrop {
                    message: msg_type,
                    callback,
                });
        }
        node
    }
}

/// Allocate a [`HewMsgNode`] for a SYSTEM/control-plane send WITHOUT minting a
/// trace root.
///
/// System sends (supervisor child-event notifications, link/monitor signals)
/// must never mint a trace context. The crash notification reaches this path
/// from `hew_actor_trap`, which runs in signal-handler-adjacent context where
/// minting a root is forbidden. So this path captures only an already-installed
/// context (via `tracing::system_context`) and otherwise carries zero/absent
/// context.
///
/// # Safety
///
/// Same requirements as [`msg_node_alloc`].
unsafe fn msg_node_alloc_sys(
    msg_type: i32,
    data: *const c_void,
    data_size: usize,
    reply_channel: *mut c_void,
) -> *mut HewMsgNode {
    // SAFETY: forwards the caller's `data`/`data_size`/`reply_channel` contract.
    unsafe {
        msg_node_alloc_with_trace(
            msg_type,
            data,
            data_size,
            reply_channel,
            crate::tracing::system_context(),
            crate::actor_caller::HewCallerStamp::default(),
        )
    }
}

/// The queue node embedded in an unqueued envelope the caller owns.
///
/// # Safety
/// `envelope` is live, exclusively owned and not queued.
#[inline]
unsafe fn envelope_node(envelope: *mut HewMsgEnvelope) -> *mut HewMsgNode {
    // SAFETY: the caller's exclusive envelope owns its embedded node storage.
    unsafe { (*envelope).embedded_node.get().cast::<HewMsgNode>() }
}

/// Allocate a [`HewMsgNode`], deep-copying `data` and stamping the provided
/// `trace_context` onto the node.
///
/// The trace-context capture policy is chosen by the caller: [`msg_node_alloc`]
/// passes the minting external-send seam, while [`msg_node_alloc_sys`] passes
/// the non-minting system-send seam.
///
/// # Safety
///
/// Same requirements as [`msg_node_alloc`].
unsafe fn msg_node_alloc_with_trace(
    msg_type: i32,
    data: *const c_void,
    data_size: usize,
    reply_channel: *mut c_void,
    trace_context: HewTraceContext,
    caller: crate::actor_caller::HewCallerStamp,
) -> *mut HewMsgNode {
    if data.is_null() && data_size > 0 {
        set_last_error("msg_node_alloc_with_trace: null payload with non-zero size");
        return ptr::null_mut();
    }
    // SAFETY: copies `<= 64B` inline into the envelope (1 allocation total),
    // or allocates an external buffer + envelope for `> 64B` payloads.
    let envelope = unsafe {
        if data_size <= crate::cow_envelope::INLINE_PAYLOAD_CAP {
            let src = if data_size > 0 { data } else { ptr::null() };
            hew_msg_envelope_new_inline(src, data_size, None)
        } else {
            let buf = mailbox_malloc(data_size);
            if buf.is_null() {
                return ptr::null_mut();
            }
            libc::memcpy(buf, data, data_size);
            let env = hew_msg_envelope_new(buf, data_size, None);
            if env.is_null() {
                crate::mem::buf_free(buf);
                return ptr::null_mut();
            }
            env
        }
    };
    if envelope.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the fresh envelope is unqueued and owned here.
    let node = unsafe { envelope_node(envelope) };
    // SAFETY: `node` points to `(*envelope).embedded_node` owned exclusively.
    unsafe {
        ptr::write(&raw mut (*node).next, AtomicPtr::new(ptr::null_mut()));
        (*node).msg_type = msg_type;
        (*node).data = (*envelope).payload;
        (*node).data_size = data_size;
        (*node).reply_channel = reply_channel;
        (*node).obligated = !reply_channel.is_null();
        (*node).envelope = envelope;
        (*node).trace_context = trace_context;
        (*node).payload_class = 0;
        (*node).caller = caller;
        (*envelope).sent.stamp(caller);
        (*node).cancel_token_handle = 0;
        crate::request_state::bind_reply(envelope, reply_channel.cast());
    }

    #[cfg(test)]
    track_ask_node_for_test(node, reply_channel);
    node
}

/// Initialize the queue node of an existing owned envelope.
///
/// # Safety
///
/// `envelope` must be a live, unqueued envelope obtained from
/// [`hew_msg_envelope_new`] or [`hew_msg_envelope_new_inline`].
unsafe fn msg_node_init_owned(
    msg_type: i32,
    envelope: *mut HewMsgEnvelope,
    reply_channel: *mut c_void,
) -> *mut HewMsgNode {
    // SAFETY: the caller transfers its unqueued envelope.
    let node = unsafe { envelope_node(envelope) };

    // SAFETY: `node` is the envelope's own node, owned exclusively.
    unsafe {
        ptr::write(&raw mut (*node).next, AtomicPtr::new(ptr::null_mut()));
        (*node).msg_type = msg_type;
        // Keep the C ABI view borrowed from the same owned payload.
        (*node).data = (*envelope).payload;
        (*node).data_size = (*envelope).payload_size;
        (*node).reply_channel = reply_channel;
        (*node).obligated = !reply_channel.is_null();
        (*node).envelope = envelope;
        crate::request_state::bind_reply(envelope, reply_channel.cast());
        let trace = (*envelope).delivery.trace;
        (*node).trace_context = if trace.span_id == 0 {
            crate::tracing::for_send()
        } else {
            trace
        };
        // Explicit zero-init for the mailbox-envelope ABI fields.
        (*node).payload_class = 0;
        let caller = crate::actor_caller::local_sender();
        (*node).caller = caller;
        (*envelope).sent.stamp(caller);
        (*node).cancel_token_handle = 0;
    }

    #[cfg(test)]
    track_ask_node_for_test(node, reply_channel);
    node
}

pub(crate) unsafe fn retire_orphaned_ask_sender_ref(reply_channel: *mut c_void) {
    if reply_channel.is_null() {
        return;
    }

    // SAFETY: a mailbox owns one sender-side reply reference per ask it still
    // owns.
    unsafe {
        crate::reply_channel::hew_reply_channel_retire_orphaned_ask_sender_ref(
            reply_channel.cast(),
        );
    }
}

/// Nodes detached from a terminal mailbox under its single-consumer lock.
///
/// The intrusive list deliberately reuses each exclusively-owned node's
/// `next` field. This avoids allocating while the terminal lock is held and,
/// more importantly, lets the lock protect only queue detachment. Payload drop
/// glue, ask-reply retirement, resume enqueues, and their scheduler wakeups all
/// run later in [`DetachedTerminalNodes::retire`], after the lock is released.
struct DetachedTerminalNodes {
    head: *mut HewMsgNode,
    notify_not_full: bool,
}

impl DetachedTerminalNodes {
    fn new() -> Self {
        Self {
            head: ptr::null_mut(),
            notify_not_full: false,
        }
    }

    fn is_empty(&self) -> bool {
        self.head.is_null()
    }

    /// Add one exclusively-owned dequeued node to the detached list.
    ///
    /// # Safety
    ///
    /// `node` must be non-null, exclusively owned, and no longer reachable
    /// from either mailbox queue.
    unsafe fn push(&mut self, node: *mut HewMsgNode) {
        // SAFETY: caller owns `node`; its queue link is no longer observed.
        unsafe { (*node).next.store(self.head, Ordering::Relaxed) };
        self.head = node;
    }

    /// Retire every detached node after terminal serialization is released.
    ///
    /// `mailbox` is used only for the bounded-sender notification and must
    /// remain live for this call. Node destruction itself is independent of
    /// the mailbox because each envelope owns its typed drop callback.
    ///
    /// # Safety
    ///
    /// Every node in this list must remain exclusively owned by the list.
    unsafe fn retire(mut self, mailbox: &HewMailbox) {
        if self.notify_not_full {
            mailbox.notify_not_full_all();
            mailbox.wake_all_capacity_waiters();
        }
        while !self.head.is_null() {
            let node = self.head;
            // SAFETY: this list exclusively owns `node`.
            self.head = unsafe { (*node).next.load(Ordering::Relaxed) };
            // SAFETY: `node` was detached from the mailbox and is exclusively
            // owned here. This is intentionally outside terminal_reclaiming:
            // ask retirement and generated drops may wake/schedule actors.
            unsafe { hew_msg_node_free(node) };
        }
    }
}

/// Detach every currently reachable node while terminal serialization is held.
///
/// # Safety
///
/// `mb` must point to `mailbox`, which must remain live for the call. The
/// caller must hold `mailbox.terminal_reclaiming` and satisfy the terminal
/// single-consumer contract documented on [`mailbox_reclaim_queued_terminal`].
unsafe fn detach_queued_terminal_locked(mailbox: &HewMailbox) -> DetachedTerminalNodes {
    let mut detached = DetachedTerminalNodes::new();

    // Do not route terminal detachment through mailbox_try_recv_with_origin:
    // its corruption fallback destroys an undecodable system node inline.
    // Terminal serialization must contain no destructor or callback edge.
    loop {
        // SAFETY: terminal serialization provides the single consumer; yield
        // and retry through any transient mid-link producer gap until Empty.
        let node = unsafe { mailbox.sys_queue.dequeue_draining() };
        if node.is_null() {
            break;
        }
        let previous = mailbox.sys_count.fetch_sub(1, Ordering::AcqRel);
        debug_assert!(previous > 0, "system queue count underflow");
        MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
        // SAFETY: dequeue transferred exclusive ownership.
        unsafe { detached.push(node) };
    }

    // SAFETY: the caller holds terminal serialization.
    unsafe { detach_user_locked(mailbox, &mut detached) };

    detached
}

/// Detach every queued user message while terminal serialization is held.
///
/// # Safety
///
/// As [`detach_queued_terminal_locked`].
unsafe fn detach_user_locked(mailbox: &HewMailbox, detached: &mut DetachedTerminalNodes) {
    let mut retired = 0;
    if mailbox.use_slow_path {
        let mut queue = mailbox.slow_path.lock_or_recover();
        while let Some(index) = queue
            .user_queue
            .iter()
            .position(|node| !queue.reserved.contains(node))
        {
            let node = queue
                .user_queue
                .remove(index)
                .expect("located terminal node");
            let previous = mailbox.count.fetch_sub(1, Ordering::Release);
            retired += 1;
            debug_assert!(previous > 0, "slow user queue count underflow");
            MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
            detached.notify_not_full = true;
            // SAFETY: pop_front transferred exclusive ownership.
            unsafe { detached.push(node) };
        }
    } else {
        loop {
            // SAFETY: terminal serialization provides the single consumer;
            // yield and retry through any transient mid-link producer gap.
            let node = unsafe { mailbox.user_fast.dequeue_draining() };
            if node.is_null() {
                break;
            }
            let previous = mailbox.count.fetch_sub(1, Ordering::AcqRel);
            retired += 1;
            debug_assert!(previous > 0, "fast user queue count underflow");
            MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
            detached.notify_not_full = true;
            // SAFETY: dequeue transferred exclusive ownership.
            unsafe { detached.push(node) };
        }
    }
    mailbox.record_terminal_losses(retired);
}

/// Reclaim every message still queued when an actor becomes terminal.
///
/// There are three ways a live node can remain behind a terminal transition:
///
/// - a stop finalizes while user work remains queued;
/// - an idle sender enqueues, then loses its `Idle -> Runnable` wake CAS to the
///   stopper's `Idle -> Stopped` CAS;
/// - a crashing activation owns one dequeued message while later messages stay
///   queued behind it.
///
/// In every case a queued **ask** node owns a sender-side reply-channel
/// reference, and that reference is what its caller is blocked on. Until the
/// node is freed, nothing marks the channel orphaned and nothing publishes the
/// null reply that wakes the waiter. Leaving the node for `hew_mailbox_free`
/// (which may be deferred indefinitely, especially for a supervised crash)
/// converts the terminal event into a full ask-timeout stall.
///
/// [`hew_msg_node_free`] retires each node's ask sender reference
/// ([`retire_msg_node_ask_sender_ref`]), so draining here IS the wake: every
/// stranded waiter is unblocked with the orphaned classification
/// (`HEW_REPLY_FAIL_ACTOR_STOPPED`) it would have received during mailbox
/// teardown. Non-ask user nodes and leftover system nodes are reclaimed on the
/// same pass.
///
/// # Safety
///
/// `mb` must be null or a valid mailbox pointer. The caller must still own a
/// live actor/mailbox allocation and prove that no non-terminal activation can
/// consume concurrently. The mailbox's terminal-reclaim lock serializes these
/// eligible terminal consumers:
///
/// - the worker finalizing `Stopping -> Stopped`;
/// - the direct idle stopper immediately after winning `Idle -> Stopped`; or
/// - the crash/trap authority before link/monitor/supervisor notification can
///   transfer reclamation ownership;
/// - a producer whose enqueue completed but whose wake CAS observed terminal,
///   after proving `dispatch_active == false`.
pub(crate) unsafe fn mailbox_reclaim_queued_terminal(mb: *mut HewMailbox) {
    if mb.is_null() {
        return;
    }
    // SAFETY: caller guarantees `mb` is valid.
    let mailbox = unsafe { &*mb };

    // A sender that passed the mailbox's open check before close can publish
    // after the first terminal drain. Its failed wake CAS then helps with a
    // second drain. Serialize those consumers so the lock-free MPSC queues
    // retain their single-consumer contract; waiting (rather than try-locking)
    // guarantees a producer whose enqueue already completed gets a pass after
    // an earlier drainer that may just have observed the queue empty.
    let detached = {
        let _reclaim_guard = mailbox.terminal_reclaiming.lock_or_recover();
        // SAFETY: the guard provides terminal single-consumer ownership.
        unsafe { detach_queued_terminal_locked(mailbox) }
    };
    // SAFETY: caller keeps the mailbox live; detachment owns every node.
    unsafe { detached.retire(mailbox) };
}

/// Conditionally reclaim queued terminal messages, then publish an ownership
/// release while still holding the terminal-reclaim lock.
///
/// Testing `eligible`, draining, and calling `release` in one critical section
/// closes both terminal handoffs:
///
/// - an external trap either observes the released activation and drains, or
///   the activation observes the terminal state and drains before releasing;
/// - a producer that finishes an MPSC predecessor link after the activation's
///   last drain either precedes a later activation drain or observes the
///   released owner and drains itself.
///
/// `release` is still called for a null mailbox; `eligible` is not, because
/// there is no queue to reclaim.
///
/// # Safety
///
/// `mb` must be null or a valid mailbox pointer. For a non-null pointer, the
/// caller must satisfy the safety contract of [`mailbox_reclaim_queued_terminal`]
/// whenever `eligible` returns true. Neither callback may recursively acquire
/// the mailbox's terminal-reclaim lock.
pub(crate) unsafe fn mailbox_reclaim_queued_terminal_if_then<F, R>(
    mb: *mut HewMailbox,
    mut eligible: F,
    release: R,
) where
    F: FnMut() -> bool,
    R: FnOnce(),
{
    if mb.is_null() {
        release();
        return;
    }
    // SAFETY: caller guarantees `mb` is valid.
    let mailbox = unsafe { &*mb };
    let mut release = Some(release);
    loop {
        let detached = {
            let _reclaim_guard = mailbox.terminal_reclaiming.lock_or_recover();
            if !eligible() {
                release.take().expect("release callback called once")();
                return;
            }
            // SAFETY: the guard provides terminal single-consumer ownership.
            let detached = unsafe { detach_queued_terminal_locked(mailbox) };
            if detached.is_empty() {
                // Publish dispatch release only after an empty observation made
                // under the same lock used by producer handoff. No callback or
                // wake runs in this critical section.
                release.take().expect("release callback called once")();
                return;
            }
            detached
        };
        // Keep dispatch ownership across retirement. Generated drops may
        // self-send; the next iteration catches those nodes before release.
        // SAFETY: caller keeps the mailbox live; detachment owns every node.
        unsafe { detached.retire(mailbox) };
    }
}

/// Reclaim queued terminal messages when `eligible` holds under the
/// terminal-reclaim lock.
///
/// Evaluating the ownership predicate under the same lock used by the final
/// activation drain makes the two outcomes exhaustive: either the producer
/// observes an owner that must drain afterward, or it observes the released
/// owner and performs the drain itself.
///
/// # Safety
///
/// `mb` must be null or a valid mailbox pointer. If `eligible` returns true,
/// the caller must satisfy the safety contract of
/// [`mailbox_reclaim_queued_terminal`]. `eligible` must not recursively acquire
/// the mailbox's terminal-reclaim lock.
pub(crate) unsafe fn mailbox_reclaim_queued_terminal_if<F>(mb: *mut HewMailbox, eligible: F)
where
    F: FnOnce() -> bool,
{
    if mb.is_null() {
        return;
    }
    // SAFETY: caller guarantees `mb` is valid.
    let mailbox = unsafe { &*mb };
    let detached = {
        let _reclaim_guard = mailbox.terminal_reclaiming.lock_or_recover();
        if !eligible() {
            return;
        }
        // SAFETY: the guard provides terminal single-consumer ownership.
        unsafe { detach_queued_terminal_locked(mailbox) }
    };
    // SAFETY: caller keeps the mailbox live; detachment owns every node.
    unsafe { detached.retire(mailbox) };
}

/// Release a message: its envelope, payload and the node inside the envelope.
///
/// # Safety
///
/// `node` is a message node the caller exclusively owns, from
/// [`msg_node_alloc`] or [`msg_node_init_owned`], and is not used after this
/// call. A node whose envelope was already taken releases nothing.
pub unsafe extern "C" fn hew_msg_node_free(node: *mut HewMsgNode) {
    cabi_guard!(node.is_null());
    #[cfg(test)]
    untrack_ask_node_for_test(node);
    // SAFETY: the caller exclusively owns `node`, which lives inside its
    // envelope: take every field before releasing the envelope frees it.
    unsafe {
        let env = std::mem::replace(&mut (*node).envelope, ptr::null_mut());
        let reply_channel = std::mem::replace(&mut (*node).reply_channel, ptr::null_mut());
        if !env.is_null() && (*env).release_start.is_some() {
            (*env).release_reply = reply_channel;
            crate::cow_envelope::release(env);
            return;
        }
        // Payload cleanup settles before the sender's completion reference.
        crate::cow_envelope::release(env);
        retire_orphaned_ask_sender_ref(reply_channel);
    }
}

/// Reclaim a raw C submission that never transferred its fields or reply.
///
/// # Safety
/// The caller exclusively owns this unpublished node and returns refusal to
/// the source, which still owns the payload fields and sender reference.
unsafe fn refuse_raw_node(node: *mut HewMsgNode) {
    // SAFETY: the raw ingress envelope only owns its copied byte allocation.
    unsafe {
        (*(*node).envelope).ingress_drop = None;
        (*node).reply_channel = ptr::null_mut();
        hew_msg_node_free(node);
    }
}

// ── Lock-free MPSC queue ────────────────────────────────────────────────

/// `msg_type` stamped on the MPSC stable stub.
///
/// This value is ARBITRARY and carries no invariant. The whole `i32` space is
/// live and user-reachable, so no number here could be a sentinel: the public
/// mailbox contract leaves `msg_type` an unrestricted `i32` that
/// [`hew_mailbox_send`] forwards verbatim, [`msg_node_alloc`] copies the
/// caller's value unchanged, and protocol tags are the low 32 bits of a
/// `SipHash` reinterpreted bit-for-bit as `i32` — a hash ending in
/// `0x8000_0000` yields exactly `i32::MIN`. A C-ABI caller can enqueue a real
/// message stamped with this constant today, and that is fine.
///
/// The stub is told apart from a real message by POINTER IDENTITY
/// ([`MpscQueue::stub_ptr`]) alone. No code anywhere reads a stub's
/// `msg_type`, and correctness must never come to depend on it.
const MPSC_STUB_MSG_TYPE: i32 = i32::MIN;

/// Allocate the stable stub node for an intrusive MPSC queue.
///
/// The stub is a permanently-live placeholder that exists only to simplify the
/// empty/non-empty transitions of the Vyukov algorithm. It is never returned to
/// a consumer, so it carries no payload: null data and [`MPSC_STUB_MSG_TYPE`].
fn alloc_stub_node() -> *mut HewMsgNode {
    // SAFETY: malloc(sizeof HewMsgNode) — POD-like struct, no drop glue.
    let node = mailbox_malloc(std::mem::size_of::<HewMsgNode>()).cast::<HewMsgNode>();
    if node.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: `node` is non-null, properly aligned, and we own it exclusively.
    unsafe {
        ptr::write(&raw mut (*node).next, AtomicPtr::new(ptr::null_mut()));
        (*node).msg_type = MPSC_STUB_MSG_TYPE;
        (*node).data = ptr::null_mut();
        (*node).data_size = 0;
        (*node).reply_channel = ptr::null_mut();
        (*node).obligated = false;
        // The stub never carries an envelope.
        (*node).envelope = ptr::null_mut();
        (*node).trace_context = HewTraceContext::default();
        // Explicit zero-init for the mailbox-envelope ABI fields.
        // See msg_node_alloc for the rationale; same invariant applies here.
        (*node).payload_class = 0;
        (*node).caller = crate::actor_caller::HewCallerStamp::default();
        (*node).cancel_token_handle = 0;
    }
    node
}

/// Lock-free MPSC queue using a stable-stub Vyukov-style algorithm.
///
/// Multiple producers enqueue via an atomic swap on `head`. A single
/// consumer dequeues from `tail`. A heap-allocated stub node remains live for
/// the queue's full lifetime so producers never race a freed former stub.
struct MpscQueue {
    /// Producer-contended swap target isolated on its own cache line so
    /// producer pushes do not false-share with the consumer's `tail`/`stub`.
    head: crate::util::CachePadded<AtomicPtr<HewMsgNode>>,
    tail: UnsafeCell<*mut HewMsgNode>,
    stub: *mut HewMsgNode,
}

impl std::fmt::Debug for MpscQueue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // SAFETY: Debug output only snapshots the consumer tail pointer; the
        // queue itself remains responsible for single-consumer access.
        let tail = unsafe { *self.tail.get() };
        f.debug_struct("MpscQueue")
            .field("head", &self.head.load(Ordering::Relaxed))
            .field("tail", &tail)
            .field("stub", &self.stub)
            .finish()
    }
}

// SAFETY: Producers only touch the atomic `head` plus their own node's `next`.
// The single consumer owns `tail` through the queue's API contract.
unsafe impl Sync for MpscQueue {}
// SAFETY: The queue may move between threads; ownership invariants are the same
// as for `Sync`.
unsafe impl Send for MpscQueue {}

#[derive(Debug, PartialEq, Eq)]
enum TryDequeueResult {
    Node(*mut HewMsgNode),
    Empty,
    Inconsistent,
}

impl MpscQueue {
    fn new() -> Option<Self> {
        let stub = alloc_stub_node();
        if stub.is_null() {
            return None;
        }
        Some(Self {
            head: crate::util::CachePadded(AtomicPtr::new(stub)),
            tail: UnsafeCell::new(stub),
            stub,
        })
    }

    #[inline]
    fn stub_ptr(&self) -> *mut HewMsgNode {
        self.stub
    }

    /// Build the [`TryDequeueResult::Node`] handed back to the single consumer.
    ///
    /// Every success return routes through here so the stub-escape invariant
    /// has exactly one statement instead of one per exit. The consumer
    /// re-injects the stable stub on each drain-to-empty and must always step
    /// over it: the caller frees what it receives, while producers hold a live
    /// pointer to the stub for the queue's whole lifetime, so handing it out
    /// would leave them linking through freed memory.
    ///
    /// `debug_assert!` rather than a release check — this is the per-message
    /// dequeue hot path, and the algorithm already keeps the invariant by
    /// construction (a stub tail is stepped over before any pop, and the single
    /// consumer is the only party that re-enqueues it). The assertion exists to
    /// catch a future edit to that algorithm, not a condition reachable today.
    #[inline]
    fn consumer_success(&self, node: *mut HewMsgNode) -> TryDequeueResult {
        debug_assert!(
            node != self.stub_ptr(),
            "MPSC stable stub escaped to the consumer; freeing it would leave producers linking through freed memory"
        );
        TryDequeueResult::Node(node)
    }

    /// Enqueue a node. Safe for concurrent producers.
    ///
    /// # Safety
    ///
    /// `node` must be a valid, exclusively-owned `HewMsgNode` with
    /// `node.next` set to null.
    unsafe fn enqueue(&self, node: *mut HewMsgNode) {
        // SAFETY: `node` is valid and exclusively owned. Set next to null
        // before publishing.
        unsafe { (*node).next.store(ptr::null_mut(), Ordering::Relaxed) };

        let prev = self.head.swap(node, Ordering::AcqRel);
        #[cfg(test)]
        run_mpsc_post_swap_pre_link_hook(self, node);
        // SAFETY: `prev` is either the stable stub or a previously-enqueued
        // live node. Linking with Release publishes `node` to the consumer.
        unsafe {
            (*prev).next.store(node, Ordering::Release);
        }
    }

    /// Single-consumer dequeue step. Returns [`TryDequeueResult::Inconsistent`]
    /// when a producer has exchanged `head` but not yet linked `prev.next`.
    unsafe fn try_dequeue_once(&self) -> TryDequeueResult {
        // SAFETY: Single-consumer invariant grants exclusive access to `tail`.
        let tail = unsafe { *self.tail.get() };
        // SAFETY: `tail` is always the stub or a live queued node.
        let next = unsafe { (*tail).next.load(Ordering::Acquire) };
        let stub = self.stub_ptr();

        if tail == stub {
            if next.is_null() {
                if self.head.load(Ordering::Acquire) != stub {
                    return TryDequeueResult::Inconsistent;
                }
                return TryDequeueResult::Empty;
            }
            // SAFETY: `next` is the first real node after the stable stub.
            unsafe { *self.tail.get() = next };
            // SAFETY: `next` became the consumer tail, so pop_inner sees a
            // valid live node under the same single-consumer invariant.
            return unsafe { self.pop_inner(next) };
        }

        if !next.is_null() {
            // SAFETY: advance consumer tail to the successor before returning
            // the current tail node to the caller for freeing.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        let head = self.head.load(Ordering::Acquire);
        if tail != head {
            return TryDequeueResult::Inconsistent;
        }

        // Queue holds a single real node. Re-inject the stable stub so the
        // consumer can pop the last node without ever freeing the stub
        // seen by producers.
        // SAFETY: the stable stub stays live for the queue lifetime and may be
        // re-enqueued by the single consumer.
        unsafe { self.enqueue(stub) };
        // SAFETY: `tail` is still live here; either stub linking completed or
        // we observe an in-flight producer and retry.
        let next = unsafe { (*tail).next.load(Ordering::Acquire) };
        if !next.is_null() {
            // SAFETY: `next` is the successor just observed from the current
            // consumer tail, so updating the tail preserves the invariant.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        TryDequeueResult::Inconsistent
    }

    /// Helper after advancing past the stable stub.
    unsafe fn pop_inner(&self, tail: *mut HewMsgNode) -> TryDequeueResult {
        // SAFETY: `tail` is the first real node after the stable stub.
        let next = unsafe { (*tail).next.load(Ordering::Acquire) };

        if !next.is_null() {
            // SAFETY: `next` is the successor just observed from the current
            // consumer tail, so updating the tail preserves the invariant.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        let head = self.head.load(Ordering::Acquire);
        if tail != head {
            return TryDequeueResult::Inconsistent;
        }

        let stub = self.stub_ptr();
        // SAFETY: the stable stub stays live for the queue lifetime and may be
        // re-enqueued by the single consumer.
        unsafe { self.enqueue(stub) };
        // SAFETY: `tail` remains live until the caller frees the returned node.
        let next = unsafe { (*tail).next.load(Ordering::Acquire) };
        if !next.is_null() {
            // SAFETY: `next` is the successor just observed from the current
            // consumer tail, so updating the tail preserves the invariant.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        TryDequeueResult::Inconsistent
    }

    /// Whether the node that the next dequeue returns is linked. False may
    /// also mean that its producer is still linking it.
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    unsafe fn has_front(&self) -> bool {
        // SAFETY: the single consumer has exclusive access to `tail`, which is
        // the stub or a live queued node.
        unsafe {
            let tail = *self.tail.get();
            tail != self.stub_ptr() || !(*tail).next.load(Ordering::Acquire).is_null()
        }
    }

    /// Try to dequeue a node. **Single-consumer only.**
    ///
    /// Spins briefly when a producer is mid-enqueue between `head.swap` and
    /// `prev.next.store`, and returns [`TryDequeueResult::Inconsistent`]
    /// instead of collapsing it to empty so draining callers can yield and
    /// retry until the queue is genuinely [`TryDequeueResult::Empty`].
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    unsafe fn try_dequeue(&self) -> TryDequeueResult {
        const SPIN_LIMIT: usize = 64;
        for _ in 0..SPIN_LIMIT {
            // SAFETY: try_dequeue owns the single-consumer contract for the
            // duration of this call and delegates one dequeue step.
            match unsafe { self.try_dequeue_once() } {
                TryDequeueResult::Node(node) => return TryDequeueResult::Node(node),
                TryDequeueResult::Empty => return TryDequeueResult::Empty,
                TryDequeueResult::Inconsistent => std::hint::spin_loop(),
            }
        }
        TryDequeueResult::Inconsistent
    }

    /// Dequeue one node for a terminal or teardown drain, yielding and
    /// retrying whenever a producer is preempted between `head.swap` and
    /// `prev.next.store`.
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    unsafe fn dequeue_draining(&self) -> *mut HewMsgNode {
        loop {
            // SAFETY: caller upholds the single-consumer invariant.
            match unsafe { self.try_dequeue() } {
                TryDequeueResult::Node(node) => return node,
                TryDequeueResult::Empty => return ptr::null_mut(),
                TryDequeueResult::Inconsistent => std::thread::yield_now(),
            }
        }
    }

    /// Drain and free all remaining nodes (including the stable stub).
    ///
    /// # Safety
    ///
    /// No concurrent access may occur. All nodes must have been allocated
    /// by `msg_node_alloc` (or `alloc_stub_node`).
    unsafe fn drain_and_free(&self) {
        loop {
            // SAFETY: caller guarantees exclusive teardown access, so dequeue
            // may yield through any transient mid-link gap until truly empty.
            let node = unsafe { self.dequeue_draining() };
            if node.is_null() {
                break;
            }
            // Route every node through hew_msg_node_free so that any queued
            // ask/reply channels are retired and their waiters unblocked with
            // an empty reply before the memory is freed.
            // SAFETY: dequeue transferred exclusive ownership of `node`.
            unsafe { hew_msg_node_free(node) };
        }
        // Free the stable stub last: the one node not inside an envelope.
        // SAFETY: the stub was allocated by `mailbox_malloc` at queue creation
        // and is still exclusively owned during teardown.
        unsafe { crate::mem::buf_free(self.stub_ptr().cast()) };
    }
}

// ── Mailbox ─────────────────────────────────────────────────────────────

/// Mutex-protected queue used by complex overflow policies that need
/// queue traversal or blocking.
#[derive(Debug)]
struct SlowPathQueue {
    user_queue: VecDeque<*mut HewMsgNode>,
    /// Policy victims stay unreadable until the unpublished replacement commits.
    reserved: Vec<*mut HewMsgNode>,
}

/// Identity of one [`BlockedSender`] registration, minted at
/// [`mailbox_await_send`] and handed back to the caller so a later detach
/// names the registration rather than the read-slot address that carried it.
///
/// Slot allocations are recycled ([`crate::read_slot`]), so a detach keyed on
/// `waiter.slot == slot` can match a different registration that reused the
/// freed address. The registration id is minted from a monotonic
/// counter scoped to the whole process and never reused, so it identifies
/// exactly the registration that minted it.
pub(crate) type BlockedSenderId = u64;

/// Monotonic counter for [`BlockedSenderId`]; never reuses an id within a
/// process. `0` is reserved as "no registration" (an admitted-immediately
/// send never parks a waiter and so never needs to be detached).
static NEXT_BLOCKED_SENDER_ID: AtomicU64 = AtomicU64::new(1);

/// Mint the next [`BlockedSenderId`].
fn next_blocked_sender_id() -> BlockedSenderId {
    // 1 is the first valid id; in practice u64 will never wrap during a process.
    NEXT_BLOCKED_SENDER_ID.fetch_add(1, Ordering::Relaxed)
}

/// One producer continuation parked by a full `overflow: block;` mailbox. The
/// mailbox owns the copied node and one retained read-slot ref until admission,
/// cancellation, or close wins the registration race.
#[derive(Debug)]
struct BlockedSender {
    id: BlockedSenderId,
    sender: ActorIncarnation,
    slot: *mut HewReadSlot,
    node: *mut HewMsgNode,
}

// SAFETY: slots and nodes remain live under explicit retained ownership; the
// sender incarnation is copied scalar identity and carries no allocation.
unsafe impl Send for BlockedSender {}

// SAFETY: The raw pointers in the queue are only accessed while holding
// the mutex, and each pointer is exclusively owned by the mailbox.
unsafe impl Send for SlowPathQueue {}

/// Returns `true` if the given overflow policy requires the mutex slow path.
const fn needs_slow_path(policy: HewOverflowPolicy) -> bool {
    matches!(
        policy,
        HewOverflowPolicy::Block | HewOverflowPolicy::DropOld | HewOverflowPolicy::Coalesce
    )
}

/// A position is a waiter credit. Readiness observers (timers and transfers)
/// have no position. Only the front may use a vacancy.
#[derive(Debug)]
enum Waiter {
    Native(Weak<crate::wake::OwnedWaker>),
    Cooperative(BlockedSender),
    Foreign(BlockedSenderId),
}

#[derive(Debug)]
struct Waiters {
    /// Keep the next sender behind an unpublished native promotion.
    promoting: bool,
    fifo: VecDeque<Waiter>,
}

impl Waiters {
    fn full(&self, mailbox: &HewMailbox) -> bool {
        self.fifo.len() >= mailbox.limits().1 as usize
    }

    fn idle(&self) -> bool {
        !self.promoting && self.fifo.is_empty()
    }

    fn drain(&mut self) -> (Vec<BlockedSender>, Vec<Arc<crate::wake::OwnedWaker>>) {
        let mut cooperative = Vec::new();
        let mut native = Vec::new();
        for entry in self.fifo.drain(..) {
            match entry {
                Waiter::Cooperative(sender) => cooperative.push(sender),
                Waiter::Native(weak) => {
                    if let Some(waker) = weak.upgrade() {
                        native.push(waker);
                    }
                }
                Waiter::Foreign(_) => {}
            }
        }
        (cooperative, native)
    }

    fn prune_dead_native_front(&mut self) {
        while matches!(
            self.fifo.front(),
            Some(Waiter::Native(weak)) if weak.strong_count() == 0
        ) {
            self.fifo.pop_front();
        }
    }
}

fn remove_parked(mailbox: &HewMailbox, id: BlockedSenderId) -> Option<BlockedSender> {
    let mut waiters = mailbox.waiters.lock_or_recover();
    let index = waiters
        .fifo
        .iter()
        .position(|entry| matches!(entry, Waiter::Cooperative(sender) if sender.id == id))?;
    let Waiter::Cooperative(sender) = waiters.fifo.remove(index)? else {
        unreachable!("the waiter lock pins the selected registration")
    };
    Some(sender)
}

/// Cancellation must not pin a mailbox or follow a reused channel address.
pub(crate) struct ParkedAsk {
    mailbox: Weak<HewMailbox>,
    id: BlockedSenderId,
}

impl ParkedAsk {
    pub(crate) fn cancel(self) {
        if let Some(waiter) = self
            .mailbox
            .upgrade()
            .and_then(|mailbox| remove_parked(&mailbox, self.id))
        {
            // SAFETY: removal won against both admission and close. The node
            // owns the sender reference and its unpublished payload.
            unsafe { hew_msg_node_free(waiter.node) };
        }
    }
}

#[derive(Debug)]
pub(crate) struct CapacityRegistration {
    pub(crate) waker: Arc<crate::wake::OwnedWaker>,
    charged: Option<Weak<HewMailbox>>,
    readiness: Option<Weak<HewMailbox>>,
}

impl CapacityRegistration {
    pub(crate) fn new(waker: Arc<crate::wake::OwnedWaker>) -> Self {
        Self {
            waker,
            charged: None,
            readiness: None,
        }
    }

    fn release_readiness(&mut self) {
        if let Some(mailbox) = self.readiness.take().and_then(|weak| weak.upgrade()) {
            mailbox.capacity_readiness().unregister(&self.waker);
        }
    }

    pub(crate) fn release(&mut self) {
        self.release_readiness();
        let Some(mailbox) = self.charged.take().and_then(|weak| weak.upgrade()) else {
            return;
        };
        {
            let mut waiters = mailbox.waiters.lock_or_recover();
            let key = Arc::downgrade(&self.waker);
            let Some(index) = waiters
                .fifo
                .iter()
                .position(|entry| matches!(entry, Waiter::Native(waker) if waker.ptr_eq(&key)))
            else {
                return;
            };
            waiters.fifo.remove(index);
            if index != 0 {
                return;
            }
        }
        // Cancellation can win after the only dequeue. Hand the vacancy
        // to the next producer even if the receiver is now idle.
        mailbox.advance_waiters();
    }

    pub(crate) fn subscribe(&mut self, mailbox: &HewMailbox) {
        if self
            .charged
            .as_ref()
            .is_some_and(|old| !old.ptr_eq(&mailbox.weak))
        {
            self.release();
        }
        if self
            .readiness
            .as_ref()
            .is_some_and(|old| !old.ptr_eq(&mailbox.weak))
        {
            self.release_readiness();
        }
    }

    fn subscribe_readiness(&mut self, mailbox: &HewMailbox) {
        if self
            .readiness
            .as_ref()
            .is_some_and(|old| old.ptr_eq(&mailbox.weak))
        {
            return;
        }
        self.release_readiness();
        mailbox.capacity_readiness().register(&self.waker);
        self.readiness = Some(mailbox.weak.clone());
    }
}

impl Drop for CapacityRegistration {
    fn drop(&mut self) {
        self.release();
    }
}

/// Dual-queue actor mailbox.
///
/// Uses a lock-free MPSC queue for the fast path (unbounded, `DropNew`,
/// `Fail`) and a `Mutex`-protected `VecDeque` for complex policies
/// (`Block`, `DropOld`, `Coalesce`).
#[derive(Debug)]
pub struct HewMailbox {
    /// An actor published by main during Finish may take its first handler
    /// submission from main. User messages sent by any producer consume it.
    first_turn: AtomicU8,
    /// Lock-free user message queue (used when `!needs_slow_path`).
    user_fast: MpscQueue,
    /// Lock-free system message queue.
    sys_queue: MpscQueue,
    /// Mutex-protected user queue for Block/DropOld/Coalesce policies.
    slow_path: Mutex<SlowPathQueue>,
    /// Queued user messages plus bounded fast-path slots reserved by in-flight
    /// producers.
    pub(crate) count: AtomicI64,
    /// Approximate system-queue message count for observability.
    sys_count: AtomicUsize,
    /// Upper half: capacity (zero for unbounded). Lower half: waiter credits.
    limits: AtomicU64,
    /// Separate from the queue so close in a policy callback cannot deadlock.
    waiters: Mutex<Waiters>,
    readiness: crate::wake::ReadinessRegistrations,
    /// Registrations may outlive this incarnation. Cancellation can upgrade
    /// the weak reference only while its mailbox still exists.
    weak: Weak<Self>,
    receiver: std::sync::OnceLock<ActorIncarnation>,
    /// Policy applied when user-queue is at capacity.
    overflow: HewOverflowPolicy,
    /// Presence flag paired with [`Self::coalesce_match_fn`] so sends with no
    /// matcher pay one acquire load.
    has_coalesce_match_fn: std::sync::atomic::AtomicBool,
    /// Optional exact key matcher used by [`HewOverflowPolicy::Coalesce`].
    coalesce_match_fn: Mutex<Option<HewCoalesceMatchFn>>,
    /// Fallback policy (`HewOverflowPolicy` discriminant) used when coalesce
    /// finds no matching key.
    coalesce_fallback: AtomicI32,
    /// Presence flag paired with [`Self::message_drop_fn`] so sends with no
    /// drop callback pay one acquire load.
    has_message_drop_fn: std::sync::atomic::AtomicBool,
    /// Typed destructor copied into raw C ingress envelopes before
    /// dispatch can move their owned fields out.
    message_drop_fn: Mutex<Option<HewMessageDropFn>>,
    /// Closure and cancellation flags and the active producer count. A
    /// forceful close publishes rejection, cancellation and the end mode
    /// together.
    admission: AtomicUsize,
    /// The supervisor this actor is a child of, set before it is published.
    /// No actor or supervisor allocation is retained by this link.
    supervision: std::sync::OnceLock<crate::supervisor::Membership>,
    /// Where a stall's cancellation of the parked handler turn stands: none,
    /// requested or taken. The actor goes on. See
    /// [`mailbox_request_turn_cancel`].
    turn_cancel: AtomicU8,
    /// Serializes terminal drains across the terminal publisher, an active
    /// scheduler owner, and a producer helping after its wake CAS loses.
    terminal_reclaiming: Mutex<()>,
    /// Predicate mutex for senders parked on `not_full`.
    ///
    /// Close serializes with the check-to-park seam without acquiring the
    /// queue mutex. A sender joins this predicate before releasing the queue.
    block_wait: Mutex<()>,
    /// Condvar notified when a user message is consumed, waking blocked senders.
    not_full: Condvar,
    /// High-water mark: maximum `count` value observed.
    pub(crate) high_water_mark: AtomicI64,
    losses: [AtomicU64; 6],
    /// The owning actor type's dispatch function, keying the terminal losses
    /// that outlive this incarnation; zero until an actor adopts the mailbox.
    pub(crate) owner_type: AtomicUsize,
    /// Whether this mailbox uses the slow (mutex) path for user messages.
    use_slow_path: bool,
}

const FIRST_TURN_UNSENT: u8 = 0;
const FIRST_TURN_FROM_MAIN: u8 = 1;
const FIRST_TURN_SENT: u8 = 2;

const ADMISSION_CLOSED: usize = 1 << (usize::BITS - 1);
const ADMISSION_TERMINATED: usize = 1 << (usize::BITS - 2);
const ADMISSION_STOP: usize = 1 << (usize::BITS - 3);
const ADMISSION_COUNT: usize = ADMISSION_STOP - 1;

/// Queued user messages retired at terminal stop, by the owning actor type's
/// dispatch function. Each incarnation's own count goes with its allocation;
/// this one lasts the process and is bounded by the program's actor types.
static TERMINAL_LOSSES_BY_TYPE: crate::lifetime::PoisonSafe<Vec<(usize, u64)>> =
    crate::lifetime::PoisonSafe::new(Vec::new());

/// Every actor type's terminal losses, as `(dispatch function, count)`.
pub(crate) fn terminal_losses_by_type() -> Vec<(usize, u64)> {
    TERMINAL_LOSSES_BY_TYPE.access(|counts| counts.clone())
}

impl HewMailbox {
    pub(crate) fn capacity_readiness(&self) -> &crate::wake::ReadinessRegistrations {
        &self.readiness
    }

    fn limits(&self) -> (u32, u32) {
        let word = self.limits.load(Ordering::Acquire);
        #[expect(
            clippy::cast_possible_truncation,
            reason = "the low word is the independent waiter limit"
        )]
        ((word >> 32) as u32, word as u32)
    }

    pub(crate) fn capacity(&self) -> i64 {
        match self.limits().0 {
            0 => -1,
            capacity => i64::from(capacity),
        }
    }

    pub(crate) fn set_waiters(&self, limit: u32) {
        self.limits
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |old| {
                Some((old & !u64::from(u32::MAX)) | u64::from(limit))
            })
            .expect("updating waiter credits cannot fail");
    }

    pub(crate) fn bind_wait_receiver(&self, receiver: ActorIncarnation) {
        self.receiver.get_or_init(|| receiver);
    }

    /// A free queue slot belongs to the notified head until it publishes
    /// or relinquishes its position. The caller holds the slow queue lock.
    fn can_enqueue_now(&self) -> bool {
        self.count.load(Ordering::Acquire) < self.capacity()
            && (self.overflow != HewOverflowPolicy::Block || self.waiters.lock_or_recover().idle())
    }

    /// Serialize a native caller's FIFO position with claiming a queued slot.
    /// A successful promotion retires the charge before another registration
    /// can inspect the bound. The reservation includes unpublished nodes.
    fn reserve_or_park(
        &self,
        registration: Option<&mut CapacityRegistration>,
    ) -> Result<bool, SendOutcome> {
        let mut waiters = self.waiters.lock_or_recover();
        if self.is_closed() {
            return Err(SendOutcome::Closed);
        }
        waiters.prune_dead_native_front();
        let first = waiters.fifo.front().is_none_or(|head| {
            let Waiter::Native(head) = head else {
                return false;
            };
            registration
                .as_ref()
                .is_some_and(|entry| head.ptr_eq(&Arc::downgrade(&entry.waker)))
        });
        if first && !waiters.promoting && try_reserve_capacity(self) {
            if let Some(entry) = registration {
                if entry.charged.take().is_some() {
                    waiters.fifo.pop_front();
                    // Keep publication ordered even if several slots opened at once.
                    waiters.promoting = true;
                    return Ok(true);
                }
            }
            return Ok(false);
        }
        if let Some(entry) = registration {
            if entry.charged.is_none() {
                if waiters.full(self) {
                    return Err(SendOutcome::Failed);
                }
                waiters
                    .fifo
                    .push_back(Waiter::Native(Arc::downgrade(&entry.waker)));
                entry.charged = Some(self.weak.clone());
            }
        }
        Err(SendOutcome::WouldWait)
    }

    /// Capacity may become available through dequeue, rollback or growth.
    fn promote_senders(&self, queue: &mut SlowPathQueue) -> Vec<BlockedSender> {
        let mut promoted = Vec::new();
        let mut senders = self.waiters.lock_or_recover();
        while !senders.promoting
            && !self.is_closed()
            && self.count.load(Ordering::Acquire) < self.capacity()
        {
            senders.prune_dead_native_front();
            let Some(Waiter::Cooperative(waiter)) = senders
                .fifo
                .pop_front_if(|entry| matches!(entry, Waiter::Cooperative(_)))
            else {
                break;
            };
            enqueue_bounded_slow_path_node(self, queue, waiter.node);
            update_high_water_mark(self);
            MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
            promoted.push(waiter);
        }
        promoted
    }

    fn wake_promoted(promoted: &[BlockedSender]) {
        for waiter in promoted {
            // SAFETY: removal transferred this retained slot and the queue owns the node.
            unsafe { wake_blocked_sender(waiter, ReadStatus::Data) };
        }
    }

    /// Wake only the eligible FIFO head waiter (or non-FIFO readiness observers
    /// when permitted) rather than broadcasting to every parked native caller.
    fn notify_capacity_ready(&self) {
        if self.is_closed() {
            self.wake_all_capacity_waiters();
            return;
        }
        let (native_head, wake_foreign, wake_readiness) = {
            let mut waiters = self.waiters.lock_or_recover();
            let capacity = self.capacity();
            let has_vacancy = capacity <= 0 || self.count.load(Ordering::Acquire) < capacity;
            let non_block = self.overflow != HewOverflowPolicy::Block;
            if waiters.promoting {
                (None, false, non_block)
            } else if has_vacancy {
                let native_head = loop {
                    match waiters.fifo.front() {
                        Some(Waiter::Native(weak)) => {
                            if let Some(waker) = weak.upgrade() {
                                break Some(waker);
                            }
                            waiters.fifo.pop_front();
                        }
                        _ => break None,
                    }
                };
                if native_head.is_some() {
                    (native_head, false, non_block)
                } else {
                    match waiters.fifo.front() {
                        Some(Waiter::Foreign(_)) => (None, true, non_block),
                        Some(Waiter::Cooperative(_)) => (None, false, non_block),
                        Some(Waiter::Native(_)) => unreachable!("upgraded or popped above"),
                        None => (None, false, true),
                    }
                }
            } else {
                (None, false, false)
            }
        };
        if let Some(waker) = native_head {
            waker.wake();
        }
        if wake_foreign {
            self.notify_not_full_all();
        }
        if wake_readiness {
            self.readiness.notify();
        }
    }

    /// Wake every parked native FIFO waiter and non-FIFO readiness observer,
    /// used during shutdown/drain when every parked caller must re-poll.
    pub(crate) fn wake_all_capacity_waiters(&self) {
        let native_wakers: Vec<_> = {
            let mut waiters = self.waiters.lock_or_recover();
            waiters.fifo.retain(|entry| match entry {
                Waiter::Native(weak) => weak.strong_count() != 0,
                Waiter::Cooperative(_) | Waiter::Foreign(_) => true,
            });
            waiters
                .fifo
                .iter()
                .filter_map(|entry| match entry {
                    Waiter::Native(weak) => weak.upgrade(),
                    Waiter::Cooperative(_) | Waiter::Foreign(_) => None,
                })
                .collect()
        };
        for waker in native_wakers {
            waker.wake();
        }
        self.readiness.notify();
    }

    /// Unlike a dequeue, rollback or cancellation can expose a vacancy
    /// without a running consumer. Publish queued copies and wake the exact
    /// receiver incarnation before notifying producers that must repoll.
    fn advance_waiters(&self) {
        if self.overflow == HewOverflowPolicy::Block
            && self.count.load(Ordering::Acquire) < self.capacity()
        {
            let promoted = self.promote_senders(&mut self.slow_path.lock_or_recover());
            Self::wake_promoted(&promoted);
            if !promoted.is_empty() {
                if let Some(pin) = self
                    .receiver
                    .get()
                    .copied()
                    .and_then(crate::lifetime::live_actors::pin_incarnation)
                {
                    // SAFETY: the pin keeps the original receiver alive during the wake.
                    unsafe { crate::actor::finish_mailbox_enqueue(pin.as_ptr(), pin.actor()) };
                }
            }
        }
        self.notify_capacity_ready();
    }

    fn resize(&self, capacity: u32, waiters: Option<u32>) {
        // Serialize with slow admission and FIFO registration. The fast path
        // sees the pair at once and never takes either lock.
        let mut queue = self.slow_path.lock_or_recover();
        let registrations = self.waiters.lock_or_recover();
        let previous = self
            .limits
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |old| {
                let credits = waiters.map_or(old & u64::from(u32::MAX), u64::from);
                Some((u64::from(capacity) << 32) | credits)
            })
            .expect("updating mailbox limits cannot fail");
        drop(registrations);
        if u64::from(capacity) <= previous >> 32 {
            return;
        }
        let promoted = self.promote_senders(&mut queue);
        drop(queue);
        Self::wake_promoted(&promoted);
        self.notify_capacity_ready();
    }

    pub(crate) fn allow_first_main_turn(&self) {
        // A producer may already have sent to the actor during construction.
        let _ = self.first_turn.compare_exchange(
            FIRST_TURN_UNSENT,
            FIRST_TURN_FROM_MAIN,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
    }

    pub(crate) fn allows_first_main_turn(&self) -> bool {
        self.first_turn.load(Ordering::Acquire) == FIRST_TURN_FROM_MAIN
    }

    fn publishing_user_message(&self) {
        if self.first_turn.load(Ordering::Relaxed) != FIRST_TURN_SENT {
            self.first_turn.store(FIRST_TURN_SENT, Ordering::Release);
        }
    }

    pub(crate) fn record_timer_loss(&self, actor: u64, message: i32, rejected: bool) {
        let (counter, event) = if rejected {
            (5, crate::tracing::SPAN_TIMER_REJECTED)
        } else {
            (4, crate::tracing::SPAN_TIMER_REFUSED)
        };
        self.record_loss(counter);
        crate::tracing::record_substrate_event(actor, event, message);
    }

    fn record_loss(&self, policy: usize) {
        if crate::observe::observe_hot_tier_enabled() {
            self.losses[policy].fetch_add(1, Ordering::Relaxed);
        }
    }

    /// Count the queued user messages one terminal pass retired, on this
    /// incarnation and on its actor type.
    fn record_terminal_losses(&self, retired: u64) {
        if retired == 0 || !crate::observe::observe_hot_tier_enabled() {
            return;
        }
        self.losses[3].fetch_add(retired, Ordering::Relaxed);
        let owner_type = self.owner_type.load(Ordering::Relaxed);
        TERMINAL_LOSSES_BY_TYPE.access(|counts| {
            match counts.iter_mut().find(|(key, _)| *key == owner_type) {
                Some((_, count)) => *count += retired,
                None => counts.push((owner_type, retired)),
            }
        });
    }

    pub(crate) fn loss_counts(&self) -> [u64; 6] {
        self.losses
            .each_ref()
            .map(|value| value.load(Ordering::Relaxed))
    }

    pub(crate) fn stats(&self) -> hew_observe_protocol::MailboxStats {
        let [dropped_new, dropped_old, coalesced, dropped_on_stop, ..] = self.loss_counts();
        hew_observe_protocol::MailboxStats {
            capacity: self.capacity(),
            policy: match self.overflow {
                HewOverflowPolicy::Block => "block",
                HewOverflowPolicy::DropNew => "drop_new",
                HewOverflowPolicy::DropOld => "drop_old",
                HewOverflowPolicy::Coalesce => "coalesce",
                HewOverflowPolicy::Fail => "fail",
            }
            .to_owned(),
            dropped_new,
            dropped_old,
            coalesced,
            dropped_on_stop,
        }
    }
}

struct AdmissionGuard<'a>(&'a HewMailbox);

impl Drop for AdmissionGuard<'_> {
    fn drop(&mut self) {
        self.0.admission.fetch_sub(1, Ordering::AcqRel);
    }
}

impl HewMailbox {
    fn enter_admission(
        &self,
        caller: crate::actor_caller::HewCallerStamp,
    ) -> Option<AdmissionGuard<'_>> {
        let mut state = self.admission.load(Ordering::Acquire);
        loop {
            if state & ADMISSION_CLOSED != 0 {
                return None;
            }
            assert!(state & ADMISSION_COUNT != ADMISSION_COUNT);
            match self.admission.compare_exchange_weak(
                state,
                state + 1,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => {
                    // Already counted. Refusing the caller drops the guard
                    // and releases this admission exactly once.
                    let guard = AdmissionGuard(self);
                    return self.admits(caller).then_some(guard);
                }
                Err(current) => state = current,
            }
        }
    }

    pub(crate) fn attach_supervisor(&self, supervisor: crate::supervisor::Membership) {
        let _ = self.supervision.set(supervisor);
    }

    pub(crate) fn supervision(&self) -> Option<&crate::supervisor::Membership> {
        self.supervision.get()
    }

    /// A timer and members of the outermost stopping tree can still send.
    fn admits(&self, caller: crate::actor_caller::HewCallerStamp) -> bool {
        self.supervision
            .get()
            .is_none_or(|supervision| supervision.admits(caller))
    }

    fn is_closed(&self) -> bool {
        self.admission.load(Ordering::Acquire) & ADMISSION_CLOSED != 0
    }

    fn admissions_drained(&self) -> bool {
        self.admission.load(Ordering::Acquire) & (ADMISSION_CLOSED | ADMISSION_COUNT)
            == ADMISSION_CLOSED
    }
}

impl HewMailbox {
    /// Join the check-to-park seam. All foreign producers must check
    /// their position because a condvar cannot target the FIFO head.
    fn notify_not_full_all(&self) {
        let _wait = self.block_wait.lock_or_recover();
        self.not_full.notify_all();
    }

    fn load_coalesce_match_fn(&self) -> Option<HewCoalesceMatchFn> {
        if !self.has_coalesce_match_fn.load(Ordering::Acquire) {
            return None;
        }
        *self.coalesce_match_fn.lock_or_recover()
    }

    fn store_coalesce_match_fn(&self, match_fn: Option<HewCoalesceMatchFn>) {
        let mut slot = self.coalesce_match_fn.lock_or_recover();
        *slot = match_fn;
        self.has_coalesce_match_fn
            .store(match_fn.is_some(), Ordering::Release);
    }

    fn load_coalesce_fallback(&self) -> HewOverflowPolicy {
        match self.coalesce_fallback.load(Ordering::Acquire) {
            x if x == HewOverflowPolicy::Block as i32 => HewOverflowPolicy::Block,
            x if x == HewOverflowPolicy::DropOld as i32 => HewOverflowPolicy::DropOld,
            x if x == HewOverflowPolicy::Fail as i32 => HewOverflowPolicy::Fail,
            _ => HewOverflowPolicy::DropNew,
        }
    }

    fn store_coalesce_fallback(&self, policy: HewOverflowPolicy) {
        let normalized = normalize_coalesce_fallback(policy);
        self.coalesce_fallback
            .store(normalized as i32, Ordering::Release);
    }

    fn load_message_drop_fn(&self) -> Option<HewMessageDropFn> {
        if !self.has_message_drop_fn.load(Ordering::Acquire) {
            return None;
        }
        *self.message_drop_fn.lock_or_recover()
    }

    fn store_message_drop_fn(&self, drop_fn: Option<HewMessageDropFn>) {
        let mut slot = self.message_drop_fn.lock_or_recover();
        *slot = drop_fn;
        self.has_message_drop_fn
            .store(drop_fn.is_some(), Ordering::Release);
    }

    /// Read-only accessor: `true` when the mailbox uses the mutex
    /// slow-path queue for user messages (rather than the lock-free
    /// MPSC queue).  Used by the Phase α aliased-send gate (now
    /// fail-closed; preserved for Phase β re-enable).
    #[allow(
        dead_code,
        reason = "Phase α: alias send gate is fail-closed; preserved for Phase β"
    )]
    #[inline]
    pub(crate) fn use_slow_path(&self) -> bool {
        self.use_slow_path
    }
}

/// Update the high-water mark after incrementing `count`.
fn update_high_water_mark(mb: &HewMailbox) {
    let current = mb.count.load(Ordering::Relaxed);
    let mut hwm = mb.high_water_mark.load(Ordering::Relaxed);
    while current > hwm {
        match mb.high_water_mark.compare_exchange_weak(
            hwm,
            current,
            Ordering::Relaxed,
            Ordering::Relaxed,
        ) {
            Ok(_) => break,
            Err(actual) => hwm = actual,
        }
    }
}

/// Atomically reserve one queued slot, including unpublished work.
///
/// Returns `false` without changing `count` when the mailbox is already at
/// capacity. The caller must either publish one node with
/// [`enqueue_reserved_fast_user_node`] or release the reservation if allocation
/// fails.
fn try_reserve_capacity(mb: &HewMailbox) -> bool {
    debug_assert!(mb.capacity() > 0);

    let mut current = mb.count.load(Ordering::Acquire);
    loop {
        if current >= mb.capacity() {
            return false;
        }
        match mb.count.compare_exchange_weak(
            current,
            current + 1,
            Ordering::AcqRel,
            Ordering::Acquire,
        ) {
            Ok(_) => return true,
            Err(actual) => current = actual,
        }
    }
}

fn release_capacity(mb: &HewMailbox) {
    let previous = mb.count.fetch_sub(1, Ordering::AcqRel);
    debug_assert!(previous > 0, "capacity reservation underflow");
}

// ── Constructors ────────────────────────────────────────────────────────

/// Create an unbounded mailbox.
///
/// # Safety
///
/// Returned pointer must be freed with [`hew_mailbox_free`].
#[must_use]
pub unsafe extern "C" fn hew_mailbox_new() -> *mut HewMailbox {
    new_mailbox(-1, HewOverflowPolicy::DropNew)
}

/// Create a bounded mailbox with the given capacity.
///
/// # Safety
///
/// Returned pointer must be freed with [`hew_mailbox_free`].
#[must_use]
pub unsafe extern "C" fn hew_mailbox_new_bounded(capacity: i32) -> *mut HewMailbox {
    new_mailbox(i64::from(capacity), HewOverflowPolicy::DropNew)
}

/// Create a bounded mailbox with the given capacity and overflow policy.
///
/// A `capacity` of `0` creates an unbounded mailbox.
///
/// # Safety
///
/// Returned pointer must be freed with [`hew_mailbox_free`].
#[must_use]
pub unsafe extern "C" fn hew_mailbox_new_with_policy(
    capacity: usize,
    policy: OverflowPolicy,
) -> *mut HewMailbox {
    let cap = if capacity == 0 {
        -1
    } else {
        i64::try_from(capacity).unwrap_or(i64::MAX)
    };
    new_mailbox(cap, policy)
}

fn new_mailbox(cap: i64, policy: OverflowPolicy) -> *mut HewMailbox {
    let Ok(initial) = u32::try_from(cap.max(0)) else {
        return ptr::null_mut();
    };
    let Some(user_fast) = MpscQueue::new() else {
        return ptr::null_mut();
    };
    let Some(sys_queue) = MpscQueue::new() else {
        // SAFETY: user_fast was just successfully created and has no enqueued nodes yet.
        unsafe { user_fast.drain_and_free() };
        return ptr::null_mut();
    };

    Arc::into_raw(Arc::new_cyclic(|weak| HewMailbox {
        first_turn: AtomicU8::new(FIRST_TURN_UNSENT),
        user_fast,
        sys_queue,
        slow_path: Mutex::new(SlowPathQueue {
            user_queue: VecDeque::new(),
            reserved: Vec::new(),
        }),
        count: AtomicI64::new(0),
        sys_count: AtomicUsize::new(0),
        limits: AtomicU64::new((u64::from(initial) << 32) | u64::from(initial)),
        weak: weak.clone(),
        receiver: std::sync::OnceLock::new(),
        readiness: crate::wake::ReadinessRegistrations::default(),
        waiters: Mutex::new(Waiters {
            promoting: false,
            fifo: VecDeque::new(),
        }),
        overflow: policy,
        has_coalesce_match_fn: std::sync::atomic::AtomicBool::new(false),
        coalesce_match_fn: Mutex::new(None),
        coalesce_fallback: AtomicI32::new(HewOverflowPolicy::DropNew as i32),
        has_message_drop_fn: std::sync::atomic::AtomicBool::new(false),
        message_drop_fn: Mutex::new(None),
        admission: AtomicUsize::new(0),
        supervision: std::sync::OnceLock::new(),
        turn_cancel: AtomicU8::new(TURN_CANCEL_NONE),
        terminal_reclaiming: Mutex::new(()),
        block_wait: Mutex::new(()),
        not_full: Condvar::new(),
        high_water_mark: AtomicI64::new(0),
        losses: std::array::from_fn(|_| AtomicU64::new(0)),
        owner_type: AtomicUsize::new(0),
        use_slow_path: cap > 0 && needs_slow_path(policy),
    }))
    .cast_mut()
}

/// Configure coalescing behaviour for a mailbox constructed with
/// [`OverflowPolicy::Coalesce`].
///
/// Calls on a mailbox with another overflow policy leave `use_slow_path`,
/// `overflow`, and the coalesce configuration unchanged (and set the last
/// error when `match_fn` is `Some`).
///
/// # Safety
///
/// `mb` must be null (no-op) or a valid, live [`HewMailbox`] pointer.
/// `match_fn`, when `Some`, must be a pure, non-reentrant equality comparison
/// of the typed key in both payloads and remain valid for the mailbox's
/// lifetime.
pub unsafe extern "C" fn hew_mailbox_set_coalesce_config(
    mb: *mut HewMailbox,
    match_fn: Option<HewCoalesceMatchFn>,
    fallback_policy: OverflowPolicy,
) {
    cabi_guard!(mb.is_null());
    // SAFETY: caller guarantees `mb` is a valid, live mailbox pointer.
    let mb = unsafe { &*mb };
    if mb.overflow != HewOverflowPolicy::Coalesce {
        if match_fn.is_some() {
            set_last_error(
                "hew_mailbox_set_coalesce_config: mailbox was not constructed with OverflowPolicy::Coalesce",
            );
        }
        return;
    }
    mb.store_coalesce_match_fn(match_fn);
    mb.store_coalesce_fallback(fallback_policy);
}

/// Register the typed destructor attached to subsequent raw C submissions.
///
/// # Safety
///
/// `mb` must be null (no-op) or a valid, live [`HewMailbox`] pointer.
/// `drop_fn`, when `Some`, must match every user-message payload shape routed to
/// this actor and remain valid for the mailbox's lifetime.
pub unsafe extern "C" fn hew_mailbox_set_message_drop_fn(
    mb: *mut HewMailbox,
    drop_fn: Option<HewMessageDropFn>,
) {
    cabi_guard!(mb.is_null());
    // SAFETY: caller guarantees `mb` is a valid, live mailbox pointer.
    let mb = unsafe { &*mb };
    mb.store_message_drop_fn(drop_fn);
}

unsafe fn consume_dropped_incoming(
    mb: &HewMailbox,
    msg_type: i32,
    data: *const c_void,
    data_size: usize,
) {
    mb.record_loss(0);
    if !data.is_null() {
        if let Some(drop_fn) = mb.load_message_drop_fn() {
            // SAFETY: send_with_overflow's caller guarantees the payload bytes are
            // valid for the duration of the call. DropNew reports success, so the
            // runtime must discharge the prepared owner before returning.
            unsafe { drop_fn(msg_type, data.cast_mut(), data_size) };
        }
    }
}

// ── Send (producer side) ────────────────────────────────────────────────

/// Outcome of an overflow-policy-aware send into the user queue.
///
/// FFI entry points map these variants to their own return conventions.
/// `pub(crate)` (rather than private) because the fire-and-forget local
/// send seam (`actor::actor_send_result_internal_reply`) needs the raw
/// variant, not just a collapsed status code: whether the actor must be
/// woken/scheduled depends on whether a node actually reached the queue
/// (`Enqueued`/`Coalesced`/`DroppedOld`), which is a different question
/// from whether the call should report success to the caller (`Dropped`
/// also reports success, but nothing was queued, so nothing to schedule).
#[derive(Debug, Clone, Copy)]
pub(crate) enum SendOutcome {
    /// Message was successfully enqueued.
    Enqueued,
    /// Mailbox is closed — message was not sent.
    Closed,
    /// Message intentionally dropped (`DropNew` policy).
    Dropped,
    /// Capacity is the only obstacle. A rejecting caller tightens this to Full.
    WouldWait,
    /// The receiver or a provider has not finished an ownership transfer.
    TransferPending,
    /// Definite refusal. Capacity changes cannot turn it into a waiting send.
    Failed,
    /// Oldest message was evicted to make room (`DropOld` policy).
    DroppedOld,
    /// Message payload was merged with an existing queued message
    /// (`Coalesce` policy).
    Coalesced,
    /// Memory allocation failed.
    Oom,
    /// The runtime is shutting down and refused root or external work before
    /// the message reached the mailbox. The message was not sent.
    ShuttingDown,
}

/// Core overflow-policy-aware enqueue into the user message queue.
///
/// Handles bounded-capacity checks, all five overflow policies (`Block`,
/// `DropNew`, `Fail`, `DropOld`, `Coalesce` with fallback), and the
/// unbounded fast path. Returns a [`SendOutcome`] that the caller maps
/// to its FFI return convention.
///
/// `non_blocking` controls whether `Block` waits on the condvar (`false`)
/// or immediately returns [`SendOutcome::WouldWait`] (`true`).
/// Set to `true` for [`hew_mailbox_try_send`]
/// to preserve its non-blocking contract while still applying `DropOld` and
/// `Coalesce` policies.
///
/// # Safety
///
/// - `mb` must reference a valid, live [`HewMailbox`].
/// - `data` must point to at least `data_size` readable bytes, or be null
///   when `data_size` is 0.
#[expect(
    clippy::too_many_lines,
    reason = "overflow-policy dispatch is inherently complex — splitting further would scatter the state machine"
)]
unsafe fn send_with_overflow(
    mb: &HewMailbox,
    msg_type: i32,
    data: *const c_void,
    data_size: usize,
    non_blocking: bool,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
) -> SendOutcome {
    if data.is_null() && data_size > 0 {
        set_last_error("send_with_overflow: null payload with non-zero size");
        return SendOutcome::Failed;
    }
    let Some(_admission) = mb.enter_admission(caller) else {
        return SendOutcome::Closed;
    };

    // Lock-free bounded mailboxes must claim capacity before allocating or
    // publishing a node so concurrent producers cannot all pass the same
    // check. Slow-path policies retain their mutex-backed handling below.
    if mb.capacity() > 0 && !mb.use_slow_path {
        if !try_reserve_capacity(mb) {
            let admission = declared_admission(mb.overflow, !reply_channel.is_null());
            return match admission {
                DeclaredAdmission::DiscardIncoming => {
                    // SAFETY: caller guarantees `data` is valid for this send.
                    unsafe { consume_dropped_incoming(mb, msg_type, data, data_size) };
                    SendOutcome::Dropped
                }
                DeclaredAdmission::Refuse => SendOutcome::Failed,
                DeclaredAdmission::AwaitCapacity => SendOutcome::WouldWait,
                DeclaredAdmission::EvictOldest => {
                    unreachable!("eviction uses the slow path")
                }
            };
        }

        // SAFETY: `data` validity guaranteed by caller.
        let node = unsafe {
            msg_node_alloc(
                msg_type,
                data,
                data_size,
                reply_channel,
                caller,
                mb.load_message_drop_fn(),
            )
        };
        if node.is_null() {
            release_capacity(mb);
            mb.notify_capacity_ready();
            return SendOutcome::Oom;
        }

        // SAFETY: `node` was just allocated with next == null and is owned here;
        // the successful CAS above reserved its count slot.
        unsafe { enqueue_reserved_fast_user_node(mb, node) };
        return SendOutcome::Enqueued;
    }

    // The queue lock serializes slow policy decisions. Count includes accepted
    // unpublished native reservations, so no other producer can steal a slot.
    if mb.capacity() > 0 && mb.use_slow_path {
        let mut q = mb.slow_path.lock_or_recover();
        if !mb.can_enqueue_now() {
            let declared = if mb.overflow == HewOverflowPolicy::Coalesce {
                normalize_coalesce_fallback(mb.load_coalesce_fallback())
            } else {
                mb.overflow
            };
            let admission = declared_admission(declared, !reply_channel.is_null());
            match admission {
                DeclaredAdmission::DiscardIncoming => {
                    drop(q);
                    // SAFETY: caller guarantees `data` is valid for this send.
                    unsafe { consume_dropped_incoming(mb, msg_type, data, data_size) };
                    return SendOutcome::Dropped;
                }
                DeclaredAdmission::Refuse => return SendOutcome::Failed,
                DeclaredAdmission::AwaitCapacity => {
                    // Only a blocking C producer on a block mailbox can
                    // sleep here. Other callers retain the request.
                    if non_blocking || mb.overflow != HewOverflowPolicy::Block {
                        return SendOutcome::WouldWait;
                    }
                    let mut sent = crate::edges::Sent::default();
                    sent.stamp(caller);
                    let id = next_blocked_sender_id();
                    {
                        let mut waiters = mb.waiters.lock_or_recover();
                        if mb.is_closed() {
                            return SendOutcome::Closed;
                        }
                        if waiters.full(mb) {
                            return SendOutcome::Failed;
                        }
                        waiters.fifo.push_back(Waiter::Foreign(id));
                    }
                    loop {
                        // Join the predicate before checking the head. A
                        // cancelled predecessor can notify without the queue.
                        let wait = mb.block_wait.lock_or_recover();
                        if mb.is_closed() {
                            return SendOutcome::Closed;
                        }
                        {
                            let mut waiters = mb.waiters.lock_or_recover();
                            if !waiters.promoting
                                && mb.count.load(Ordering::Acquire) < mb.capacity()
                                && matches!(waiters.fifo.front(), Some(Waiter::Foreign(front)) if *front == id)
                            {
                                waiters.fifo.pop_front();
                                break;
                            }
                        }
                        #[cfg(test)]
                        run_block_pre_wait_hook(mb);
                        drop(q);
                        drop(mb.not_full.wait_or_recover(wait));
                        q = mb.slow_path.lock_or_recover();
                    }
                    // SAFETY: `data` validity guaranteed by caller.
                    let node = unsafe {
                        msg_node_alloc(
                            msg_type,
                            data,
                            data_size,
                            reply_channel,
                            caller,
                            mb.load_message_drop_fn(),
                        )
                    };
                    if node.is_null() {
                        drop(q);
                        mb.advance_waiters();
                        return SendOutcome::Oom;
                    }
                    // SAFETY: the fresh node is unqueued and owned here.
                    unsafe { (*(*node).envelope).sent = sent };
                    enqueue_bounded_slow_path_node(mb, &mut q, node);
                    drop(q);
                    update_high_water_mark(mb);
                    MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
                    mb.advance_waiters();
                    return SendOutcome::Enqueued;
                }
                DeclaredAdmission::EvictOldest => {
                    // SAFETY: the caller supplies valid payload bytes.
                    let node = unsafe {
                        msg_node_alloc(
                            msg_type,
                            data,
                            data_size,
                            reply_channel,
                            caller,
                            mb.load_message_drop_fn(),
                        )
                    };
                    if node.is_null() {
                        return SendOutcome::Oom;
                    }
                    let Some(displaced) = evict_oldest_one_way(mb, &mut q) else {
                        drop(q);
                        // Refusal returns the fields and reply reference to the
                        // source; only this unpublished byte copy is reclaimed.
                        // SAFETY: this producer exclusively owns the node.
                        unsafe { refuse_raw_node(node) };
                        return SendOutcome::Failed;
                    };
                    enqueue_bounded_slow_path_node(mb, &mut q, node);
                    drop(q);
                    // SAFETY: the removed node is exclusively owned outside the lock.
                    unsafe { hew_msg_node_free(displaced) };
                    update_high_water_mark(mb);
                    MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
                    return SendOutcome::DroppedOld;
                }
            }
        }
        // Below capacity is still a slow-path admission.  Do not delegate
        // to enqueue_user_node: its lock-free publication order would
        // expose `count` before this VecDeque node is protected.
        // SAFETY: `data` validity guaranteed by caller.
        let node = unsafe {
            msg_node_alloc(
                msg_type,
                data,
                data_size,
                reply_channel,
                caller,
                mb.load_message_drop_fn(),
            )
        };
        if node.is_null() {
            return SendOutcome::Oom;
        }
        enqueue_bounded_slow_path_node(mb, &mut q, node);
        drop(q);
        update_high_water_mark(mb);
        MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
        return SendOutcome::Enqueued;
    }

    // Unbounded fast path, or a slow-path mailbox currently below capacity.
    // SAFETY: `data` validity guaranteed by caller.
    let node = unsafe {
        msg_node_alloc(
            msg_type,
            data,
            data_size,
            reply_channel,
            caller,
            mb.load_message_drop_fn(),
        )
    };
    if node.is_null() {
        return SendOutcome::Oom;
    }

    // SAFETY: `node` was just allocated with next == null and is owned here.
    unsafe { enqueue_user_node(mb, node) };
    SendOutcome::Enqueued
}

/// Enqueue an owned, fully-initialized user message node into the
/// mailbox's user queue and update the shared counters.
///
/// Routes to the slow-path mutex queue or the lock-free fast queue
/// depending on `mb.use_slow_path`. The shared `count` reservation is
/// published before the node becomes reachable, then the high-water mark and
/// global sent counter are updated. Used for unbounded sends and
/// mutex-backed sends below capacity; bounded lock-free sends use
/// [`enqueue_reserved_fast_user_node`] because their CAS reservation has
/// already incremented `count`.
///
/// # Safety
///
/// `node` must be a valid, exclusively-owned [`HewMsgNode`] with
/// `node.next == null`. Ownership of the node transfers into the queue.
unsafe fn enqueue_user_node(mb: &HewMailbox, node: *mut HewMsgNode) {
    #[cfg(test)]
    // SAFETY: production publishes the count reservation before reachability.
    unsafe {
        enqueue_user_node_inner(mb, node, true);
    }

    #[cfg(not(test))]
    {
        mb.count.fetch_add(1, Ordering::Release);
        // SAFETY: caller transfers an exclusively owned node.
        unsafe { link_user_node(mb, node) };
        update_high_water_mark(mb);
        MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
    }
}

/// Publish an already-allocated node to a bounded mutex-backed mailbox.
///
/// The caller must hold `slow_path` continuously from its admission decision
/// (ordinary capacity or the native terminal-event exception)
/// through this publication. Count includes accepted native reservations whose
/// payloads remain unpublished until their ownership transaction commits.
fn enqueue_bounded_slow_path_node(mb: &HewMailbox, q: &mut SlowPathQueue, node: *mut HewMsgNode) {
    debug_assert!(mb.use_slow_path);
    debug_assert!(mb.capacity() > 0);

    mb.count.fetch_add(1, Ordering::Release);
    mb.publishing_user_message();
    q.user_queue.push_back(node);
}

/// Link an exclusively owned node into the selected user queue.
///
/// # Safety
///
/// `node` must be a valid, exclusively-owned [`HewMsgNode`] with
/// `node.next == null`. Ownership transfers into the queue.
unsafe fn link_user_node(mb: &HewMailbox, node: *mut HewMsgNode) {
    mb.publishing_user_message();
    if mb.use_slow_path {
        let mut q = mb.slow_path.lock_or_recover();
        q.user_queue.push_back(node);
    } else {
        // SAFETY: `node` was allocated with next == null.
        unsafe { mb.user_fast.enqueue(node) };
    }
}

#[cfg(test)]
unsafe fn enqueue_user_node_inner(
    mb: &HewMailbox,
    node: *mut HewMsgNode,
    publish_count_first: bool,
) {
    // SAFETY: production publishes the count reservation before reachability.
    if publish_count_first {
        mb.count.fetch_add(1, Ordering::Release);
        run_user_count_publication_hook(node);
    }
    // SAFETY: caller transfers an exclusively owned node.
    unsafe { link_user_node(mb, node) };
    if !publish_count_first {
        run_user_count_publication_hook(node);
        mb.count.fetch_add(1, Ordering::Release);
    }
    update_high_water_mark(mb);
    MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
}

/// Publish a node after [`try_reserve_capacity`] has already
/// incremented `count`.
///
/// # Safety
///
/// `node` must be a valid, exclusively-owned [`HewMsgNode`] with
/// `node.next == null`, and the caller must own one capacity reservation.
unsafe fn enqueue_reserved_fast_user_node(mb: &HewMailbox, node: *mut HewMsgNode) {
    mb.publishing_user_message();
    debug_assert!(mb.capacity() > 0);
    debug_assert!(!mb.use_slow_path);

    // SAFETY: `node` was allocated with next == null.
    unsafe { mb.user_fast.enqueue(node) };
    update_high_water_mark(mb);
    MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
}

/// Admit one envelope and its optional sender-side reply reference together.
/// Rejection preserves both references for the caller.
///
/// # Safety
/// The mailbox is pinned and both references are unpublished and uniquely owned.
#[cfg(test)]
pub(crate) unsafe fn try_admit_native_request(
    mb: &HewMailbox,
    msg_type: i32,
    envelope: *mut HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    caller: crate::actor_caller::HewCallerStamp,
) -> SendOutcome {
    // SAFETY: preserves the caller's pinned mailbox and unique references.
    unsafe { admit_native_request(mb, msg_type, envelope, reply, obligated, false, caller) }
}

/// Admit a terminal attachment event behind queued data, bypassing capacity.
#[cfg(test)]
pub(crate) unsafe fn admit_native_terminal(
    mb: &HewMailbox,
    msg_type: i32,
    envelope: *mut HewMsgEnvelope,
) -> SendOutcome {
    // SAFETY: the caller pins the mailbox and owns the unpublished envelope.
    unsafe {
        admit_native_request(
            mb,
            msg_type,
            envelope,
            ptr::null_mut(),
            true,
            true,
            crate::actor_caller::local_sender(),
        )
    }
}

/// What a destination's declared mailbox policy does with a submission that
/// found its queue full.
///
/// This is the one interpreter of the declaration. C and native producers
/// differ in how they prepare an owned envelope and handle a refusal, never in
/// what the declaration means.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum DeclaredAdmission {
    /// Lose the arriving message; the destination owns it from here.
    DiscardIncoming,
    /// Lose the oldest queued submission and admit the arriving message.
    EvictOldest,
    /// Wait for a slot. A caller that must not block reports a full queue and
    /// lets its own sender decide.
    AwaitCapacity,
    /// Report a full queue and hand the message back.
    Refuse,
}

/// Read the declaration. `policy` is the mailbox's own `overflow` clause, or -
/// once a coalescing mailbox has looked for the message its key supersedes and
/// missed - the fallback that declaration names.
const fn declared_admission(policy: HewOverflowPolicy, obligated: bool) -> DeclaredAdmission {
    if obligated {
        return DeclaredAdmission::AwaitCapacity;
    }
    match policy {
        HewOverflowPolicy::DropNew => DeclaredAdmission::DiscardIncoming,
        HewOverflowPolicy::DropOld => DeclaredAdmission::EvictOldest,
        HewOverflowPolicy::Block => DeclaredAdmission::AwaitCapacity,
        // A `coalesce` policy only reaches here with no key to supersede, and
        // its fallback is what answers.
        HewOverflowPolicy::Fail | HewOverflowPolicy::Coalesce => DeclaredAdmission::Refuse,
    }
}

/// Evict the oldest queued one-way message so a `drop_old` admission has room.
///
/// A queued completion call owes its caller a reply, so it is never the one
/// evicted: dropping it would leave that caller waiting for a reply no handler
/// will send. When every queued message is a completion call there is nothing
/// this policy may discard and the submission reports a full queue instead.
fn evict_oldest_one_way(mb: &HewMailbox, queue: &mut SlowPathQueue) -> Option<*mut HewMsgNode> {
    let index = queue.user_queue.iter().position(|&node| {
        // SAFETY: the queue lock pins every queued node.
        !queue.reserved.contains(&node) && unsafe { !(*node).obligated }
    })?;
    let old = queue.user_queue.remove(index)?;
    mb.count.fetch_sub(1, Ordering::Release);
    mb.record_loss(1);
    Some(old)
}

/// One accepted slot or policy victim, held before payload ownership changes.
/// The mailbox remains pinned by the caller and close waits for its admission.
pub(crate) struct NativeReservation<'a> {
    mailbox: &'a HewMailbox,
    _admission: AdmissionGuard<'a>,
    node: *mut HewMsgNode,
    victim: *mut HewMsgNode,
    coalesced: bool,
    counted: bool,
    promoted: bool,
}

impl Drop for NativeReservation<'_> {
    fn drop(&mut self) {
        if self.promoted {
            self.mailbox.waiters.lock_or_recover().promoting = false;
            if self.node.is_null() {
                self.mailbox.advance_waiters();
            }
        }
        if self.node.is_null() {
            return;
        }
        if !self.victim.is_null() {
            let mut queue = self.mailbox.slow_path.lock_or_recover();
            queue.reserved.retain(|node| *node != self.victim);
        }
        if self.counted {
            release_capacity(self.mailbox);
        }
        // SAFETY: refusal returns both unpublished references to their caller.
        unsafe {
            (*self.node).envelope = ptr::null_mut();
            (*self.node).reply_channel = ptr::null_mut();
            hew_msg_node_free(self.node);
        }
        if self.counted || !self.victim.is_null() {
            self.mailbox.advance_waiters();
        }
    }
}

impl NativeReservation<'_> {
    /// Publish only after the entire payload graph has committed and resumed.
    /// A close that wins afterwards consumes the admitted payload under the
    /// receiver's existing disposal protocol; it never returns its fields.
    /// # Safety
    /// The caller has committed ownership and keeps the mailbox pinned.
    pub(crate) unsafe fn publish(mut self) -> SendOutcome {
        let mb = self.mailbox;
        mb.publishing_user_message();
        let node = self.node;
        if mb.use_slow_path {
            let mut queue = mb.slow_path.lock_or_recover();
            if !self.victim.is_null() {
                queue.reserved.retain(|entry| *entry != self.victim);
            }
            if mb.is_closed() {
                if self.counted {
                    release_capacity(mb);
                }
                self.node = ptr::null_mut();
                drop(queue);
                // SAFETY: this post-commit request belongs to receiver cleanup.
                unsafe { hew_msg_node_free(node) };
                return SendOutcome::Enqueued;
            }
            if self.victim.is_null() {
                queue.user_queue.push_back(node);
                self.node = ptr::null_mut();
            } else {
                let index = queue
                    .user_queue
                    .iter()
                    .position(|entry| *entry == self.victim)
                    .expect("reserved policy victim remains pinned");
                if self.coalesced {
                    let displaced = self.victim;
                    queue.user_queue[index] = node;
                    self.node = ptr::null_mut();
                    drop(queue);
                    mb.record_loss(2);
                    // SAFETY: replacing the slot in-place preserves queue order
                    // and avoids UAF when `displaced` is embedded inside its envelope.
                    unsafe {
                        hew_msg_node_free(displaced);
                    }
                    mb.capacity_readiness().notify();
                    return SendOutcome::Coalesced;
                }
                let displaced = queue.user_queue.remove(index).expect("reserved victim");
                queue.user_queue.push_back(node);
                self.node = ptr::null_mut();
                drop(queue);
                mb.record_loss(1);
                // SAFETY: removal transferred this old message's ownership.
                unsafe { hew_msg_node_free(displaced) };
            }
        } else {
            self.node = ptr::null_mut();
            if mb.is_closed() {
                release_capacity(mb);
                // SAFETY: close consumes the already committed request.
                unsafe { hew_msg_node_free(node) };
                return SendOutcome::Enqueued;
            }
            // SAFETY: the reservation has already counted this unpublished node.
            unsafe { mb.user_fast.enqueue(node) };
        }
        update_high_water_mark(mb);
        MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
        // A promoted caller already holds its FIFO turn, so its publication
        // admits nobody under `Block`. Under every other policy a one-way
        // sender that met the unpublished slot waits on readiness to decide
        // its policy, and no vacancy will announce this publication to it.
        if mb.use_slow_path && (!self.promoted || mb.overflow != HewOverflowPolicy::Block) {
            mb.capacity_readiness().notify();
        }
        SendOutcome::Enqueued
    }
}

/// Reserve the declared admission before acquiring the recipient's value graph.
/// Failure leaves the old queue and caller's request unchanged. A declared
/// `DropNew` consumes its incoming payload without consulting recipient quota.
/// # Safety
/// The mailbox is pinned; envelope and reply are unpublished unique references.
#[expect(
    clippy::too_many_lines,
    clippy::too_many_arguments,
    reason = "one policy decision reserves its existing queue seam"
)]
pub(crate) unsafe fn reserve_registered_request<'a>(
    mb: &'a HewMailbox,
    msg_type: i32,
    envelope: *mut HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    terminal: bool,
    caller: crate::actor_caller::HewCallerStamp,
    registration: Option<&mut CapacityRegistration>,
) -> Result<NativeReservation<'a>, SendOutcome> {
    let admission = mb.enter_admission(caller).ok_or(SendOutcome::Closed)?;
    // SAFETY: this wrapper borrows both caller-owned references until commit.
    let node = unsafe { msg_node_init_owned(msg_type, envelope, reply) };
    // SAFETY: the node is fresh and not reachable from either queue.
    unsafe {
        (*node).obligated = obligated;
        (*node).caller = caller;
        (*envelope).sent.stamp(caller);
    }
    let mut reservation = NativeReservation {
        mailbox: mb,
        _admission: admission,
        node,
        victim: ptr::null_mut(),
        coalesced: false,
        counted: false,
        promoted: false,
    };
    if mb.use_slow_path {
        let mut queue = mb.slow_path.lock_or_recover();
        if mb.is_closed() {
            return Err(SendOutcome::Closed);
        }
        if !terminal && (obligated || mb.overflow == HewOverflowPolicy::Block) {
            reservation.promoted = mb.reserve_or_park(registration)?;
            reservation.counted = true;
            return Ok(reservation);
        }
        let occupied = mb.count.load(Ordering::Acquire);
        if !terminal && occupied >= mb.capacity() {
            // A concurrent replacement pins its victim. An unpublished slot
            // may also supply a match or an evictable message. Neither proves
            // refusal, even for a sender that rejects capacity waits.
            if !queue.reserved.is_empty() || usize::try_from(occupied) != Ok(queue.user_queue.len())
            {
                if let Some(entry) = registration {
                    entry.subscribe_readiness(mb);
                }
                return Err(SendOutcome::TransferPending);
            }
            let declared = if mb.overflow == HewOverflowPolicy::Coalesce {
                if let Some(same_key) = mb.load_coalesce_match_fn() {
                    let victim = queue.user_queue.iter().copied().find(|node| {
                        // SAFETY: the queue lock pins initialized payloads and the caller pins its envelope.
                        !queue.reserved.contains(node)
                            && unsafe {
                                !(**node).obligated
                                    && (**node).msg_type == msg_type
                                    && !(**node).envelope.is_null()
                                    && same_key(
                                        msg_type,
                                        hew_msg_envelope_payload_ptr((**node).envelope),
                                        hew_msg_envelope_payload_ptr(envelope),
                                    ) != 0
                            }
                    });
                    if let Some(victim) = victim {
                        queue.reserved.push(victim);
                        reservation.victim = victim;
                        reservation.coalesced = true;
                        return Ok(reservation);
                    }
                }
                normalize_coalesce_fallback(mb.load_coalesce_fallback())
            } else {
                mb.overflow
            };
            match declared_admission(declared, obligated) {
                DeclaredAdmission::DiscardIncoming => {
                    drop(queue);
                    drop(reservation);
                    mb.record_loss(0);
                    // SAFETY: declared loss consumes the caller's one incoming reference
                    // after `reservation` has detached its embedded node.
                    unsafe {
                        hew_msg_envelope_release(envelope);
                    }
                    return Err(SendOutcome::Dropped);
                }
                DeclaredAdmission::EvictOldest => {
                    let victim = queue
                        .user_queue
                        .iter()
                        .copied()
                        .find(|node| {
                            // SAFETY: the queue lock pins every initialized candidate.
                            !queue.reserved.contains(node) && unsafe { !(**node).obligated }
                        })
                        .ok_or(SendOutcome::Failed)?;
                    queue.reserved.push(victim);
                    reservation.victim = victim;
                    return Ok(reservation);
                }
                DeclaredAdmission::AwaitCapacity => {
                    if let Some(entry) = registration {
                        entry.subscribe_readiness(mb);
                    }
                    return Err(SendOutcome::WouldWait);
                }
                DeclaredAdmission::Refuse => return Err(SendOutcome::Failed),
            }
        }
        mb.count.fetch_add(1, Ordering::Release);
    } else if mb.capacity() > 0 && !terminal && obligated {
        reservation.promoted = mb.reserve_or_park(registration)?;
    } else if mb.capacity() > 0 && !terminal {
        if !try_reserve_capacity(mb) {
            let admission = declared_admission(mb.overflow, obligated);
            if admission == DeclaredAdmission::AwaitCapacity {
                return Err(SendOutcome::WouldWait);
            }
            if admission == DeclaredAdmission::DiscardIncoming {
                drop(reservation);
                mb.record_loss(0);
                // SAFETY: the caller's incoming reference transfers to declared loss
                // after `reservation` has detached its embedded node.
                unsafe {
                    hew_msg_envelope_release(envelope);
                }
                return Err(SendOutcome::Dropped);
            }
            return Err(SendOutcome::Failed);
        }
    } else {
        mb.count.fetch_add(1, Ordering::Release);
    }
    reservation.counted = true;
    Ok(reservation)
}

#[cfg(test)]
unsafe fn admit_native_request(
    mb: &HewMailbox,
    msg_type: i32,
    envelope: *mut HewMsgEnvelope,
    reply: *mut c_void,
    obligated: bool,
    terminal: bool,
    caller: crate::actor_caller::HewCallerStamp,
) -> SendOutcome {
    loop {
        // SAFETY: this test helper retains the live mailbox and envelope until admission.
        match unsafe {
            reserve_registered_request(
                mb, msg_type, envelope, reply, obligated, terminal, caller, None,
            )
        } {
            // SAFETY: the reservation is the exclusive unpublished request owner.
            Ok(reservation) => return unsafe { reservation.publish() },
            Err(SendOutcome::TransferPending) => {
                std::thread::yield_now();
            }
            Err(outcome) => return outcome,
        }
    }
}

/// Send a message to the mailbox (user queue), deep-copying `data`.
///
/// Returns `0` ([`HewError::Ok`]) on success, `-1`
/// ([`HewError::ErrMailboxFull`]) if bounded and at capacity,
/// `-2` ([`HewError::ErrActorStopped`]) if the mailbox is closed,
/// or `-5` ([`HewError::ErrOom`]) if allocation fails.
///
/// # Native / WASM divergence
///
/// On native targets this function returns [`HewError::ErrActorStopped`] (`-2`)
/// when the mailbox is closed, matching the actor-layer semantics (the
/// destination actor has stopped).  The non-blocking variant
/// [`hew_mailbox_try_send`] returns [`HewError::ErrClosed`] (`-4`) instead —
/// a deliberate difference that reflects the caller's intent (non-blocking
/// callers get the raw mailbox state, blocking callers get the actor-level
/// error).
///
/// The WASM counterpart (`mailbox_wasm::hew_mailbox_send`) returns
/// [`HewError::ErrClosed`] (`-4`) for both the blocking and non-blocking
/// variants because WASM has no blocking send; the two variants are identical
/// on that target.
///
/// # Safety
///
/// - `mb` must be a valid pointer returned by [`hew_mailbox_new`] or
///   [`hew_mailbox_new_bounded`].
/// - `data` must point to at least `size` readable bytes, or be null
///   when `size` is 0.
pub unsafe extern "C-unwind" fn hew_mailbox_send(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    cabi_guard!(mb.is_null(), HewError::ErrActorStopped as i32);
    if data.is_null() && size > 0 {
        set_last_error("hew_mailbox_send: null payload with non-zero size");
        return HewError::ErrMailboxFull as i32;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };
    // SAFETY: Caller guarantees `data` points to `size` readable bytes.
    match unsafe {
        send_with_overflow(
            mb,
            msg_type,
            data,
            size,
            false,
            ptr::null_mut(),
            crate::actor_caller::local_sender(),
        )
    } {
        SendOutcome::Enqueued | SendOutcome::Coalesced | SendOutcome::DroppedOld => {
            HewError::Ok as i32
        }
        SendOutcome::Closed | SendOutcome::ShuttingDown => HewError::ErrActorStopped as i32,
        SendOutcome::Dropped
        | SendOutcome::Failed
        | SendOutcome::WouldWait
        | SendOutcome::TransferPending => HewError::ErrMailboxFull as i32,
        SendOutcome::Oom => HewError::ErrOom as i32,
    }
}

/// Send a fire-and-forget message to the mailbox (user queue), deep-copying
/// `data`. Returns the raw [`SendOutcome`] rather than a collapsed status
/// code: the caller (`actor::actor_send_result_internal_reply`) needs both
/// (a) the `HewError` status to report, and (b) whether a node actually
/// reached the queue, since only an actual enqueue needs to wake/schedule
/// the actor. A policy drop reports a distinct loss status to checked sends
/// but enqueued nothing.
///
/// A policy loss (`DropNew`, `DropOld`, or `Coalesce`) and a genuine failure
/// (`Fail`, closed mailbox, or allocation failure) must keep distinct statuses
/// so the language surface can report the exact outcome.
///
/// Not an FFI entry point — used only by the local no-reply-channel send
/// path ([`actor::actor_send_result_internal_reply`](crate::actor)) that
/// backs `Terminator::Send` (fire-and-forget `w.msg()` sends) and
/// `hew_actor_send`. The ask/reply-channel path keeps calling
/// [`hew_mailbox_send_with_reply`], whose contract is intentionally
/// untouched: an ask that silently dropped its message would leave the
/// caller's reply channel waiting forever for a reply that will never
/// arrive, so a full mailbox must stay caller-visible there regardless of
/// overflow policy.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_send`].
pub(crate) unsafe fn hew_mailbox_send_fire_and_forget(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    caller: crate::actor_caller::HewCallerStamp,
) -> SendOutcome {
    cabi_guard!(mb.is_null(), SendOutcome::Closed);
    if data.is_null() && size > 0 {
        set_last_error("hew_mailbox_send_fire_and_forget: null payload with non-zero size");
        return SendOutcome::Failed;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb_ref = unsafe { &*mb };
    // SAFETY: Caller guarantees `data` points to `size` readable bytes.
    unsafe { send_with_overflow(mb_ref, msg_type, data, size, false, ptr::null_mut(), caller) }
}

/// The block-send registration owns the copied message and parked continuation.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const MAILBOX_AWAIT_SEND_SUSPEND: i32 = 0;
/// The message was admitted immediately; the caller must continue without parking.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const MAILBOX_AWAIT_SEND_READY: i32 = 1;

/// Register a cooperative producer wait for a bounded `Block` mailbox.
///
/// On a full mailbox this copies the message into a FIFO waiter, retains
/// `slot`, mints a [`BlockedSenderId`] for the registration, and returns
/// [`MAILBOX_AWAIT_SEND_SUSPEND`] with the id. The consumer admits and wakes
/// one waiter whenever it frees a queue slot. An immediately available slot
/// admits the copied node and returns [`MAILBOX_AWAIT_SEND_READY`] with `0`
/// (no registration to detach).
///
/// # Safety
///
/// `mb`, `actor`, and `slot` must remain valid for registration; `data` must
/// cover `size` readable bytes (or be null for zero size).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn mailbox_await_send(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    actor: *mut crate::actor::HewActor,
    slot: *mut HewReadSlot,
) -> (i32, BlockedSenderId) {
    if mb.is_null() || slot.is_null() {
        return (HewError::ErrClosed as i32, 0);
    }
    if data.is_null() && size > 0 {
        set_last_error("mailbox_await_send: null payload with non-zero size");
        return (HewError::ErrMailboxFull as i32, 0);
    }
    // SAFETY: caller guarantees a live mailbox.
    let mailbox = unsafe { &*mb };
    let caller = crate::actor_caller::local_sender();
    let Some(_admission) = mailbox.enter_admission(caller) else {
        return (HewError::ErrActorStopped as i32, 0);
    };
    if mailbox.capacity() <= 0 || mailbox.overflow != HewOverflowPolicy::Block {
        return (HewError::ErrMailboxFull as i32, 0);
    }

    let mut queue = mailbox.slow_path.lock_or_recover();
    if mailbox.is_closed() {
        return (HewError::ErrActorStopped as i32, 0);
    }
    // SAFETY: the caller guarantees the readable payload range.
    let node = unsafe {
        msg_node_alloc(
            msg_type,
            data,
            size,
            ptr::null_mut(),
            caller,
            mailbox.load_message_drop_fn(),
        )
    };
    if node.is_null() {
        return (HewError::ErrOom as i32, 0);
    }
    if mailbox.can_enqueue_now() {
        enqueue_bounded_slow_path_node(mailbox, &mut queue, node);
        drop(queue);
        update_high_water_mark(mailbox);
        MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
        return (MAILBOX_AWAIT_SEND_READY, 0);
    }

    // Join the independent waiter lock while the queue is still held so a
    // consumer cannot free capacity between the final predicate check and the
    // registration. Close never takes the queue lock and therefore cannot
    // deadlock with callbacks that close from inside a coalesce traversal.
    #[cfg(test)]
    run_block_pre_wait_hook(mailbox);
    let mut waiters = mailbox.waiters.lock_or_recover();
    if mailbox.is_closed() {
        drop(waiters);
        drop(queue);
        // SAFETY: refusal preserves the source's fields and sender reference.
        unsafe { refuse_raw_node(node) };
        return (HewError::ErrActorStopped as i32, 0);
    }
    if waiters.full(mailbox) {
        drop(waiters);
        drop(queue);
        // SAFETY: refusal leaves the payload with its producer.
        unsafe { refuse_raw_node(node) };
        return (HewError::ErrMailboxFull as i32, 0);
    }
    // SAFETY: the caller owns the creator ref, so the slot is live to retain.
    unsafe { read_slot_retain(slot) };
    // SAFETY: the caller guarantees the sender is live for registration, so
    // its incarnation can be captured here. Recording the incarnation rather
    // than the pointer is what makes the later wake refuse a replacement actor
    // that reused this allocation.
    let sender = unsafe { ActorIncarnation::of(actor) };
    let id = next_blocked_sender_id();
    waiters.fifo.push_back(Waiter::Cooperative(BlockedSender {
        id,
        sender,
        slot,
        node,
    }));
    (MAILBOX_AWAIT_SEND_SUSPEND, id)
}

/// Submit an ask without parking the scheduler worker when a bounded `Block`
/// mailbox is full.
///
/// A full mailbox takes ownership of the copied node and its reply-channel
/// sender reference in the same FIFO used by cooperative fire-and-forget
/// sends. Unlike a tell waiter, an ask has no capacity-wait read slot to wake:
/// its caller is already suspended on the reply channel, which is eventually
/// resolved by the admitted handler or orphaned when mailbox teardown frees
/// the pending node.
///
/// # Safety
///
/// `mb` must be live, `data` must cover `size` readable bytes (or be null for
/// zero size), and `reply_channel` must carry the sender reference transferred
/// to the mailbox by the ask submission path.
pub(crate) unsafe fn mailbox_send_with_reply_cooperative(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
) -> i32 {
    if mb.is_null() || reply_channel.is_null() {
        return HewError::ErrClosed as i32;
    }
    if data.is_null() && size > 0 {
        set_last_error("mailbox_send_with_reply_cooperative: null payload with non-zero size");
        return HewError::ErrMailboxFull as i32;
    }
    // SAFETY: caller guarantees a live mailbox.
    let mailbox = unsafe { &*mb };
    if mailbox.capacity() <= 0 || mailbox.overflow != HewOverflowPolicy::Block {
        // SAFETY: caller guarantees the ordinary send preconditions.
        return unsafe { mailbox_send_with_reply(mb, msg_type, data, size, reply_channel, caller) };
    }
    let Some(_admission) = mailbox.enter_admission(caller) else {
        return HewError::ErrActorStopped as i32;
    };

    let mut queue = mailbox.slow_path.lock_or_recover();
    if mailbox.is_closed() {
        return HewError::ErrActorStopped as i32;
    }
    // SAFETY: the caller guarantees the readable payload and live channel.
    let node = unsafe {
        msg_node_alloc(
            msg_type,
            data,
            size,
            reply_channel,
            caller,
            mailbox.load_message_drop_fn(),
        )
    };
    if node.is_null() {
        return HewError::ErrOom as i32;
    }
    if mailbox.can_enqueue_now() {
        enqueue_bounded_slow_path_node(mailbox, &mut queue, node);
        drop(queue);
        update_high_water_mark(mailbox);
        MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
        return HewError::Ok as i32;
    }

    #[cfg(test)]
    run_block_pre_wait_hook(mailbox);
    let mut waiters = mailbox.waiters.lock_or_recover();
    if mailbox.is_closed() {
        drop(waiters);
        drop(queue);
        // SAFETY: refusal preserves the source's fields and sender reference.
        unsafe { refuse_raw_node(node) };
        return HewError::ErrActorStopped as i32;
    }
    if waiters.full(mailbox) {
        drop(waiters);
        drop(queue);
        // SAFETY: refusal leaves the payload and reply with their producer.
        unsafe { refuse_raw_node(node) };
        return HewError::ErrMailboxFull as i32;
    }
    let id = next_blocked_sender_id();
    let registration = ParkedAsk {
        mailbox: mailbox.weak.clone(),
        id,
    };
    // SAFETY: the pending node owns a live reply reference. Cancellation
    // takes the registration before joining this same waiter lock.
    if !unsafe {
        (&*reply_channel.cast::<crate::reply_channel::HewReplyChannel>()).park_ask(registration)
    } {
        drop(waiters);
        drop(queue);
        // SAFETY: no transfer occurred on the cancelled channel.
        unsafe { refuse_raw_node(node) };
        return HewError::ErrClosed as i32;
    }
    waiters.fifo.push_back(Waiter::Cooperative(BlockedSender {
        id,
        sender: ActorIncarnation::NONE,
        slot: ptr::null_mut(),
        node,
    }));
    HewError::Ok as i32
}

/// Remove an abandoned cooperative block-send registration, named by the
/// [`BlockedSenderId`] [`mailbox_await_send`] minted for it. Idempotent when
/// admission or close already consumed the waiter, and safe against slot
/// address reuse: read-slot allocations are recycled, so matching by
/// `waiter.slot == slot` could remove a different registration that reused
/// the freed address after this caller's slot was freed. The id is
/// minted from a monotonic counter that never repeats within a process, so it
/// names exactly the registration that minted it and nothing else.
///
/// # Safety
///
/// `mb` must be a live pointer supplied to [`mailbox_await_send`].
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn mailbox_detach_await_send(mb: *mut HewMailbox, id: BlockedSenderId) {
    if mb.is_null() || id == 0 {
        return;
    }
    // SAFETY: caller guarantees a live mailbox.
    let mailbox = unsafe { &*mb };
    if let Some(waiter) = remove_parked(mailbox, id) {
        // SAFETY: removal transferred exclusive ownership of the unpublished node.
        unsafe { hew_msg_node_free(waiter.node) };
        // SAFETY: the waiter owned exactly one retained slot ref.
        unsafe { hew_read_slot_free(waiter.slot) };
    }
}

/// Resolve one removed waiter after releasing all mailbox locks.
///
/// # Safety
///
/// The caller must own the waiter's retained slot ref.
unsafe fn wake_blocked_sender(waiter: &BlockedSender, status: ReadStatus) {
    if waiter.slot.is_null() {
        return;
    }
    // SAFETY: the waiter owns a retained live slot ref.
    let should_wake = unsafe { read_slot_deposit_status(waiter.slot, status) };
    if should_wake && !waiter.sender.is_none() {
        #[cfg(test)]
        run_blocked_sender_pre_wake_hook(waiter.sender.actor_id());
        crate::resume::enqueue_resume_by_incarnation(waiter.sender);
    }
    // SAFETY: the waiter owns exactly one retained slot ref.
    unsafe { hew_read_slot_free(waiter.slot) };
}

/// Send a message with an associated reply channel.
///
/// Identical to [`hew_mailbox_send`] but also sets the `reply_channel`
/// field on the allocated message node so the receiver can reply via
/// [`hew_get_reply_channel`](crate::execution_context::hew_get_reply_channel).
///
/// # Safety
///
/// - `mb` must be a valid mailbox pointer.
/// - `data` must point to at least `size` readable bytes, or be null
///   when `size` is 0.
/// - `reply_channel` must be a valid reply channel pointer (or null).
pub unsafe extern "C-unwind" fn hew_mailbox_send_with_reply(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    reply_channel: *mut c_void,
) -> i32 {
    cabi_guard!(mb.is_null(), HewError::ErrActorStopped as i32);
    if data.is_null() && size > 0 {
        set_last_error("hew_mailbox_send_with_reply: null payload with non-zero size");
        return HewError::ErrMailboxFull as i32;
    }
    // SAFETY: forwards the live mailbox and unpublished message.
    unsafe {
        mailbox_send_with_reply(
            mb,
            msg_type,
            data,
            size,
            reply_channel,
            crate::actor_caller::local_sender(),
        )
    }
}

unsafe fn mailbox_send_with_reply(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    reply_channel: *mut c_void,
    caller: crate::actor_caller::HewCallerStamp,
) -> i32 {
    cabi_guard!(mb.is_null(), HewError::ErrActorStopped as i32);
    if data.is_null() && size > 0 {
        set_last_error("mailbox_send_with_reply: null payload with non-zero size");
        return HewError::ErrMailboxFull as i32;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };
    // SAFETY: Caller guarantees `data` points to `size` readable bytes.
    match unsafe { send_with_overflow(mb, msg_type, data, size, false, reply_channel, caller) } {
        SendOutcome::Enqueued | SendOutcome::Coalesced | SendOutcome::DroppedOld => {
            HewError::Ok as i32
        }
        SendOutcome::Closed | SendOutcome::ShuttingDown => HewError::ErrActorStopped as i32,
        SendOutcome::Dropped
        | SendOutcome::Failed
        | SendOutcome::WouldWait
        | SendOutcome::TransferPending => HewError::ErrMailboxFull as i32,
        SendOutcome::Oom => HewError::ErrOom as i32,
    }
}

/// Non-blocking send that applies overflow policies without ever blocking.
///
/// Behaves identically to [`hew_mailbox_send`] for `DropOld` and `Coalesce`
/// policies (the oldest message is evicted / a matching queued message is
/// replaced in-place). For `Block`, `DropNew`, and `Fail` policies the call
/// returns [`HewError::ErrMailboxFull`] immediately rather than waiting.
///
/// Returns `0` ([`HewError::Ok`]) on success (including eviction under
/// `DropOld`/`Coalesce`), `-1` ([`HewError::ErrMailboxFull`]) if the mailbox
/// is full and the policy does not permit eviction, `-4`
/// ([`HewError::ErrClosed`]) if the mailbox is closed, or `-5`
/// ([`HewError::ErrOom`]) if allocation fails.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_send`].
pub unsafe extern "C-unwind" fn hew_mailbox_try_send(
    mb: *mut HewMailbox,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
) -> i32 {
    cabi_guard!(mb.is_null(), HewError::ErrClosed as i32);
    if data.is_null() && size > 0 {
        set_last_error("hew_mailbox_try_send: null payload with non-zero size");
        return HewError::ErrMailboxFull as i32;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };
    // SAFETY: Caller guarantees `data` points to `size` readable bytes.
    match unsafe {
        send_with_overflow(
            mb,
            msg_type,
            data,
            size,
            true,
            ptr::null_mut(),
            crate::actor_caller::local_sender(),
        )
    } {
        SendOutcome::Enqueued | SendOutcome::Coalesced | SendOutcome::DroppedOld => {
            HewError::Ok as i32
        }
        SendOutcome::Closed | SendOutcome::ShuttingDown => HewError::ErrClosed as i32,
        SendOutcome::Dropped
        | SendOutcome::Failed
        | SendOutcome::WouldWait
        | SendOutcome::TransferPending => HewError::ErrMailboxFull as i32,
        SendOutcome::Oom => HewError::ErrOom as i32,
    }
}

/// Send a runtime lifecycle signal, bypassing capacity limits.
///
/// `sys_msg` must be a [`HewSysMsg`] discriminant; any other value is refused
/// (fail-closed) rather than enqueued, so the system queue can only ever carry
/// members of the closed set. This is the privileged entry point — it is not
/// reachable from `hew_actor_send`, which routes to the USER queue.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_send`].
pub unsafe extern "C" fn hew_mailbox_send_sys(
    mb: *mut HewMailbox,
    sys_msg: i32,
    data: *mut c_void,
    size: usize,
) {
    cabi_guard!(mb.is_null());
    if data.is_null() && size > 0 {
        set_last_error("hew_mailbox_send_sys: null payload with non-zero size");
        return;
    }
    let Some(kind) = HewSysMsg::from_raw(sys_msg) else {
        set_last_error(format!(
            "hew_mailbox_send_sys: refusing system message with unknown kind {sys_msg}"
        ));
        eprintln!(
            "hew_mailbox_send_sys: refusing system message with unknown kind {sys_msg} \
             (the system queue carries only the closed HewSysMsg set)"
        );
        return;
    };
    // SAFETY: forwarded caller contract.
    let _ = unsafe { mailbox_send_sys_checked(mb, kind, data, size) };
}

/// Internal checked system send. Returns false when the message node cannot be
/// allocated; callers that claim one-shot delivery can then take an explicit
/// controlled-failure path instead of silently losing the message.
///
/// Takes the typed kind: no caller inside the runtime can put a value on the
/// system queue that is not a lifecycle signal.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_send`].
pub(crate) unsafe fn mailbox_send_sys_checked(
    mb: *mut HewMailbox,
    sys_msg: HewSysMsg,
    data: *mut c_void,
    size: usize,
) -> bool {
    cabi_guard!(mb.is_null(), false);
    if data.is_null() && size > 0 {
        set_last_error("mailbox_send_sys_checked: null payload with non-zero size");
        return false;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };

    // SAFETY: `data` validity guaranteed by caller.
    // System sends use the NON-minting node allocator: a trace root must never
    // be minted in or under the `hew_actor_trap` signal-handler context.
    let node = unsafe { msg_node_alloc_sys(sys_msg.as_i32(), data, size, ptr::null_mut()) };
    if node.is_null() {
        set_last_error(format!(
            "hew_mailbox_send_sys: failed to deliver system message ({sys_msg:?}, size={size})"
        ));
        eprintln!(
            "hew_mailbox_send_sys: failed to deliver system message ({sys_msg:?}, size={size})"
        );
        return false;
    }

    // SAFETY: `node` is freshly allocated and owned by this mailbox send.
    unsafe { enqueue_sys_node(mb, node) };
    true
}

/// Typed system send that ignores allocation failure.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_send`].
#[cfg(test)]
pub(crate) unsafe fn mailbox_send_sys(
    mb: *mut HewMailbox,
    sys_msg: HewSysMsg,
    data: *mut c_void,
    size: usize,
) {
    // SAFETY: forwarded caller contract.
    let _ = unsafe { mailbox_send_sys_checked(mb, sys_msg, data, size) };
}

unsafe fn enqueue_sys_node(mb: &HewMailbox, node: *mut HewMsgNode) {
    // SAFETY: production publishes the count reservation before reachability.
    unsafe { enqueue_sys_node_inner(mb, node, true) };
}

unsafe fn enqueue_sys_node_inner(
    mb: &HewMailbox,
    node: *mut HewMsgNode,
    publish_count_first: bool,
) {
    // Publish the reservation before the node can become reachable. A running
    // consumer may dequeue immediately after the predecessor link is stored;
    // incrementing afterward lets its fetch_sub observe zero and wrap usize.
    let sys_queue_len = if publish_count_first {
        let len = mb.sys_count.fetch_add(1, Ordering::AcqRel) + 1;
        #[cfg(test)]
        run_sys_count_publication_hook(mb);
        len
    } else {
        0
    };
    // SAFETY: `node` was just allocated with next == null.
    unsafe { mb.sys_queue.enqueue(node) };
    #[cfg(test)]
    let sys_queue_len = if publish_count_first {
        sys_queue_len
    } else {
        run_sys_count_publication_hook(mb);
        mb.sys_count.fetch_add(1, Ordering::AcqRel).wrapping_add(1)
    };
    #[cfg(not(test))]
    debug_assert!(publish_count_first);
    if sys_queue_len > SYS_QUEUE_WARN_THRESHOLD {
        eprintln!("[mailbox] warning: system queue has {sys_queue_len} messages (mailbox {mb:p})");
    }
    MESSAGES_SENT.fetch_add(1, Ordering::Relaxed);
}

/// Latch cancellation of active work without publishing a forceful end.
/// The scheduler checks this flag before each receive and continuation resume.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_request_stop(mb: *mut HewMailbox) {
    if mb.is_null() {
        return;
    }
    // SAFETY: Caller guarantees `mb` is valid when non-null.
    let mb = unsafe { &*mb };
    mb.admission.fetch_or(ADMISSION_STOP, Ordering::Release);
    // Pairs with the fence in `park_suspended_activation`: either the stopper
    // reads the parked `Suspended` state and wakes it, or the parker reads
    // this latch.
    std::sync::atomic::fence(Ordering::SeqCst);
}

/// Whether the terminal request was forceful.
///
/// # Safety
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_terminate_requested(mb: *mut HewMailbox) -> bool {
    !mb.is_null()
        // SAFETY: caller keeps the mailbox live.
        && unsafe { &*mb }.admission.load(Ordering::Acquire) & ADMISSION_TERMINATED != 0
}

/// Whether a stop has been requested on this mailbox.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null. A null mailbox is NOT a stop
/// request (fail-closed against a spurious self-stop).
pub(crate) unsafe fn mailbox_stop_requested(mb: *mut HewMailbox) -> bool {
    if mb.is_null() {
        return false;
    }
    // SAFETY: Caller guarantees `mb` is valid when non-null.
    unsafe { &*mb }.admission.load(Ordering::Acquire) & (ADMISSION_STOP | ADMISSION_TERMINATED) != 0
}

/// No stall has cancelled the current turn.
const TURN_CANCEL_NONE: u8 = 0;
/// A stall asked to cancel the parked turn; its next activation does.
const TURN_CANCEL_REQUESTED: u8 = 1;
/// The turn was cancelled and unwinds; it ends as no fault.
const TURN_CANCEL_TAKEN: u8 = 2;

/// Latch a cancellation of the parked handler turn, out of band. A stall asks
/// it of every turn that nothing can wake (HEW-SPEC-2026 §5.9.5). Unlike a
/// stop, admission stays open and the actor serves later messages. Returns
/// false when this turn's cancellation was already asked for.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_request_turn_cancel(mb: *mut HewMailbox) -> bool {
    if mb.is_null() {
        return false;
    }
    // SAFETY: Caller guarantees `mb` is valid when non-null.
    let requested = unsafe { &*mb }
        .turn_cancel
        .compare_exchange(
            TURN_CANCEL_NONE,
            TURN_CANCEL_REQUESTED,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok();
    // Pairs with the fence in `park_suspended_activation`, as for a stop.
    std::sync::atomic::fence(Ordering::SeqCst);
    requested
}

/// Whether a turn cancellation is asked for and not yet taken.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_turn_cancel_pending(mb: *mut HewMailbox) -> bool {
    !mb.is_null()
        // SAFETY: Caller guarantees `mb` is valid when non-null.
        && unsafe { &*mb }.turn_cancel.load(Ordering::Acquire) == TURN_CANCEL_REQUESTED
}

/// Take an asked-for turn cancellation, once. The caller owns the activation
/// and cancels the turn.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_take_turn_cancel(mb: *mut HewMailbox) -> bool {
    !mb.is_null()
        // SAFETY: Caller guarantees `mb` is valid when non-null.
        && unsafe { &*mb }
            .turn_cancel
            .compare_exchange(
                TURN_CANCEL_REQUESTED,
                TURN_CANCEL_TAKEN,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
}

/// Whether a stall cancelled the turn now ending: its cancellation is no
/// fault.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_turn_cancelled(mb: *mut HewMailbox) -> bool {
    !mb.is_null()
        // SAFETY: Caller guarantees `mb` is valid when non-null.
        && unsafe { &*mb }.turn_cancel.load(Ordering::Acquire) == TURN_CANCEL_TAKEN
}

/// A new turn begins: a cancellation a stall made belongs to an earlier one.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer or null, and the caller must own the
/// actor's activation.
pub(crate) unsafe fn mailbox_begin_turn(mb: *mut HewMailbox) {
    // SAFETY: Caller guarantees `mb` is valid when non-null.
    if let Some(mailbox) = unsafe { mb.as_ref() } {
        if mailbox.turn_cancel.load(Ordering::Relaxed) != TURN_CANCEL_NONE {
            mailbox
                .turn_cancel
                .store(TURN_CANCEL_NONE, Ordering::Release);
        }
    }
}

/// Discard the user messages queued behind a turn that a stall cancelled.
/// Each ask's caller is answered as by an actor that stopped; admission stays
/// open, so later messages are served.
///
/// # Safety
///
/// `mb` must be null or a valid mailbox pointer, and the caller must own the
/// actor's activation, which is the queue's only consumer.
pub(crate) unsafe fn mailbox_discard_queued(mb: *mut HewMailbox) {
    if mb.is_null() {
        return;
    }
    // SAFETY: caller guarantees `mb` is valid.
    let mailbox = unsafe { &*mb };
    let mut detached = DetachedTerminalNodes::new();
    {
        let _reclaim_guard = mailbox.terminal_reclaiming.lock_or_recover();
        // SAFETY: the guard and the caller's activation make this the single
        // consumer.
        unsafe { detach_user_locked(mailbox, &mut detached) };
    }
    // SAFETY: detachment owns every node; the mailbox outlives this call.
    unsafe { detached.retire(mailbox) };
}

// ── Close ───────────────────────────────────────────────────────────────

/// Close a mailbox so that future sends are rejected.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub(crate) unsafe fn mailbox_close(mb: *mut HewMailbox) {
    // SAFETY: the caller keeps the mailbox live.
    unsafe { close_mailbox(mb, ADMISSION_CLOSED) };
}

/// Close admission and publish termination in one operation. A worker that
/// sees the cut cancels active work, discards queued messages and skips hooks.
/// # Safety
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_close_for_termination(mb: *mut HewMailbox) {
    // SAFETY: the caller keeps the mailbox live.
    unsafe { close_mailbox(mb, ADMISSION_CLOSED | ADMISSION_TERMINATED) };
    // Pairs with the fence in park_suspended_activation before the caller
    // checks whether it needs to wake a parked turn.
    std::sync::atomic::fence(Ordering::SeqCst);
}

/// The first half of a close: refuse later sends, without waking the senders
/// that wait. A supervisor's tree does this under its lock, where nothing may
/// be woken; the close that follows wakes them.
///
/// # Safety
/// `mb` must be a valid mailbox pointer or null.
pub(crate) unsafe fn mailbox_shut(mb: *mut HewMailbox, terminated: bool) {
    // SAFETY: the caller keeps the mailbox live.
    let Some(mb) = (unsafe { mb.as_ref() }) else {
        return;
    };
    let cut = if terminated { ADMISSION_TERMINATED } else { 0 };
    mb.admission
        .fetch_or(ADMISSION_CLOSED | cut, Ordering::AcqRel);
}

unsafe fn close_mailbox(mb: *mut HewMailbox, flags: usize) {
    if mb.is_null() {
        return;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };
    // One that was only shut, or closed before, may still have waiters.
    mb.admission.fetch_or(flags, Ordering::AcqRel);
    let (blocked, native_wakers) = {
        let mut waiters = mb.waiters.lock_or_recover();
        waiters.drain()
    };
    for waiter in blocked {
        // SAFETY: draining transferred exclusive ownership of the unpublished node.
        unsafe { hew_msg_node_free(waiter.node) };
        // SAFETY: the drained waiter owns its retained slot ref; Error wakes
        // the sender so it can continue across the now-stopped recipient.
        unsafe { wake_blocked_sender(&waiter, ReadStatus::Error) };
    }
    for waker in native_wakers {
        waker.wake();
    }
    // Blocking senders join `block_wait` while still owning the queue,
    // recheck `closed`, release the queue, and atomically release
    // `block_wait` in `Condvar::wait`. Joining that dedicated predicate
    // mutex here prevents a one-shot close notification from passing the
    // check-to-park seam without recursively acquiring `slow_path` from a
    // coalesce key/drop callback. Always use the protocol: a sender may
    // already be parked even if coalesce configuration changed afterward.
    mb.notify_not_full_all();
    // A role waiter can reuse its waker on the replacement mailbox.
    // Retiring this mailbox's queued nodes must not wake it again.
    mb.capacity_readiness().finish();
}

/// Returns `true` if the mailbox has been closed.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub(crate) unsafe fn mailbox_is_closed(mb: *mut HewMailbox) -> bool {
    if mb.is_null() {
        return true;
    }
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };
    mb.is_closed()
}

/// True once close has excluded new producers and every pre-close admission
/// has finished its publication or refusal.
///
/// # Safety
/// `mb` must be a valid mailbox pointer.
pub(crate) unsafe fn mailbox_admissions_drained(mb: *mut HewMailbox) -> bool {
    if mb.is_null() {
        return true;
    }
    // SAFETY: caller keeps the mailbox live.
    unsafe { &*mb }.admissions_drained()
}

// ── Receive (consumer side) ─────────────────────────────────────────────

/// Try to receive a message. System messages have priority.
///
/// Returns a pointer to a [`HewMsgNode`] on success, or null if both
/// queues are empty. The caller owns the returned node and must free it
/// with [`hew_msg_node_free`].
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer. Only one thread may call recv
/// functions at a time (single-consumer invariant).
pub unsafe extern "C" fn hew_mailbox_try_recv(mb: *mut HewMailbox) -> *mut HewMsgNode {
    cabi_guard!(mb.is_null(), ptr::null_mut());
    // SAFETY: caller upholds the `mb`-valid + single-consumer contract.
    unsafe { mailbox_try_recv_with_origin(mb) }.node
}

/// A received node plus the typed provenance of the queue it came from.
///
/// The origin is the discriminator, and it is a TYPE: a lifecycle signal is
/// `Origin::Sys(kind)` because of the queue it arrived on, never because its
/// `msg_type` equals some reserved integer. `msg_type` is unrestricted `i32` in
/// the public C ABI ([`hew_actor_send`] / `HewDispatchFn`) and codegen message
/// tags are `SipHash` values, so a user message may legitimately carry any value
/// including a `HewSysMsg` discriminant — it is still `Origin::User` and still
/// goes to the user trampoline.
///
/// A system-queue node whose stored kind does not decode is refused
/// (`Origin::User` is NOT the fallback; see `mailbox_try_recv_with_origin`).
pub(crate) struct RecvNode {
    pub node: *mut HewMsgNode,
    pub origin: Origin,
}

/// Take the next system message, or `None` when no such message stands before
/// the user messages the caller has already seen.
///
/// # Safety
///
/// Single-consumer only, as [`mailbox_try_recv_with_origin`].
unsafe fn try_recv_sys(mb: &HewMailbox) -> Option<RecvNode> {
    let refused = RecvNode {
        node: ptr::null_mut(),
        origin: Origin::User,
    };
    // `enqueue_sys_node_inner` publishes `sys_count` before `sys_queue.enqueue`,
    // so an Acquire load of 0 guarantees no system node is reachable, and
    // `sys_queue` need not be touched.
    if mb.sys_count.load(Ordering::Acquire) == 0 {
        return None;
    }
    // SAFETY: single-consumer invariant satisfied by caller.
    match unsafe { mb.sys_queue.try_dequeue() } {
        TryDequeueResult::Node(sys_node) => {
            mb.sys_count.fetch_sub(1, Ordering::AcqRel);
            MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
            // SAFETY: `sys_node` is the non-null node just dequeued and is owned here.
            let raw = unsafe { (*sys_node).msg_type };
            let Some(kind) = HewSysMsg::from_raw(raw) else {
                // Fail-closed: a system-queue node whose kind does not decode is
                // NOT downgraded to a user message (that would hand it to the
                // application trampoline). Every runtime producer goes through the
                // typed `mailbox_send_sys*`, and the C entry point validates, so
                // reaching here means memory corruption. Drop it and report.
                eprintln!(
                    "[mailbox] refusing system-queue node with undecodable kind {raw} \
                     (mailbox {mb:p}); dropping"
                );
                // SAFETY: `sys_node` is exclusively owned here and not published.
                unsafe { hew_msg_node_free(sys_node) };
                return Some(refused);
            };
            Some(RecvNode {
                node: sys_node,
                origin: Origin::Sys(kind),
            })
        }
        // A system signal is mid-link; do not bypass it with a user message.
        TryDequeueResult::Inconsistent => Some(refused),
        // Its sender has only counted it so far, so nothing can follow from it.
        TryDequeueResult::Empty => None,
    }
}

/// Single-consumer receive that preserves system-vs-user provenance.
///
/// System messages keep priority (dequeued first), exactly as
/// [`hew_mailbox_try_recv`] — this is its provenance-carrying core.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer. Only one thread may call recv
/// functions at a time (single-consumer invariant).
pub(crate) unsafe fn mailbox_try_recv_with_origin(mb: *mut HewMailbox) -> RecvNode {
    if mb.is_null() {
        return RecvNode {
            node: ptr::null_mut(),
            origin: Origin::User,
        };
    }
    // SAFETY: Caller guarantees `mb` is valid and single-consumer.
    let mb = unsafe { &*mb };

    // System messages go first, and a system message goes before every user
    // message sent because of it, such as a call made on hearing of the end a
    // `Down` reports. So a user message is found before the system queue is
    // looked at: one that arrives only after that look may follow a system
    // message that the look missed.
    if mb.use_slow_path {
        // No user message arrives while the lock is held.
        let mut q = mb.slow_path.lock_or_recover();
        // SAFETY: single-consumer invariant satisfied by caller.
        if let Some(received) = unsafe { try_recv_sys(mb) } {
            return received;
        }
        #[cfg(test)]
        run_recv_past_sys_hook(mb);
        if q.user_queue
            .front()
            .is_some_and(|node| q.reserved.contains(node))
        {
            return RecvNode {
                node: ptr::null_mut(),
                origin: Origin::User,
            };
        }
        if let Some(node) = q.user_queue.pop_front() {
            mb.count.fetch_sub(1, Ordering::AcqRel);
            MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
            let promoted = mb.promote_senders(&mut q);
            drop(q);
            HewMailbox::wake_promoted(&promoted);
            mb.notify_capacity_ready();
            return RecvNode {
                node,
                origin: Origin::User,
            };
        }
    } else {
        // SAFETY: single-consumer invariant satisfied by caller.
        let user_waits = unsafe { mb.user_fast.has_front() };
        // SAFETY: as above.
        if let Some(received) = unsafe { try_recv_sys(mb) } {
            return received;
        }
        #[cfg(test)]
        run_recv_past_sys_hook(mb);
        if !user_waits {
            return RecvNode {
                node: ptr::null_mut(),
                origin: Origin::User,
            };
        }
        // SAFETY: single-consumer invariant satisfied by caller.
        if let TryDequeueResult::Node(node) = unsafe { mb.user_fast.try_dequeue() } {
            mb.count.fetch_sub(1, Ordering::AcqRel);
            MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
            if mb.capacity() > 0 {
                mb.notify_capacity_ready();
            }
            return RecvNode {
                node,
                origin: Origin::User,
            };
        }
    }

    RecvNode {
        node: ptr::null_mut(),
        origin: Origin::User,
    }
}

/// Try to receive a system message only.
///
/// # Safety
///
/// Same requirements as [`hew_mailbox_try_recv`].
pub unsafe extern "C" fn hew_mailbox_try_recv_sys(mb: *mut HewMailbox) -> *mut HewMsgNode {
    cabi_guard!(mb.is_null(), ptr::null_mut());
    // SAFETY: Caller guarantees `mb` is valid and single-consumer.
    let mb = unsafe { &*mb };

    // SAFETY: single-consumer invariant satisfied by caller.
    if let TryDequeueResult::Node(node) = unsafe { mb.sys_queue.try_dequeue() } {
        mb.sys_count.fetch_sub(1, Ordering::AcqRel);
        MESSAGES_RECEIVED.fetch_add(1, Ordering::Relaxed);
        return node;
    }

    ptr::null_mut()
}

// ── Queries ─────────────────────────────────────────────────────────────

/// Returns `1` if the USER queue has messages, `0` otherwise.
///
/// This is the mailbox-holder's emptiness query: it answers "is there work for
/// me" without revealing anything about the runtime-private system lane. It is
/// the `stable` half of the split described on [`hew_mailbox_has_messages`].
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub unsafe extern "C" fn hew_mailbox_has_user_messages(mb: *mut HewMailbox) -> i32 {
    cabi_guard!(mb.is_null(), 0);
    // SAFETY: Caller guarantees `mb` is valid.
    let mb = unsafe { &*mb };

    if mb.use_slow_path {
        let q = mb.slow_path.lock_or_recover();
        i32::from(!q.user_queue.is_empty())
    } else {
        i32::from(mb.count.load(Ordering::Acquire) > 0)
    }
}

/// Returns `1` if EITHER queue has messages, `0` otherwise.
///
/// System-lane aware, therefore runtime-internal: a caller that can distinguish
/// an empty mailbox from one holding only a queued `Exit`/`Down`/supervisor
/// signal has observed privileged state, which is ingress in the same sense
/// that minting a system node is. Only the scheduler — the system queue's sole
/// legitimate consumer — has a reason to ask this question, so this half stays
/// `internal` and user code gets [`hew_mailbox_has_user_messages`] instead.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub unsafe extern "C" fn hew_mailbox_has_messages(mb: *mut HewMailbox) -> i32 {
    cabi_guard!(mb.is_null(), 0);
    // SAFETY: Caller guarantees `mb` is valid.
    if unsafe { &*mb }.sys_count.load(Ordering::Acquire) > 0 {
        return 1;
    }

    // SAFETY: Caller guarantees `mb` is valid.
    unsafe { hew_mailbox_has_user_messages(mb) }
}

/// Return the number of user messages in the mailbox.
/// Use [`hew_mailbox_sys_len`] to observe system-message backlog.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub unsafe extern "C" fn hew_mailbox_len(mb: *const HewMailbox) -> usize {
    cabi_guard!(mb.is_null(), 0);
    // SAFETY: Caller guarantees `mb` is valid.
    let count = unsafe { &*mb }.count.load(Ordering::Acquire);
    usize::try_from(count).unwrap_or(0)
}

/// Return the number of system messages in the mailbox.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub unsafe extern "C" fn hew_mailbox_sys_len(mb: *const HewMailbox) -> usize {
    cabi_guard!(mb.is_null(), 0);
    // SAFETY: Caller guarantees `mb` is valid.
    unsafe { &*mb }.sys_count.load(Ordering::Acquire)
}

/// Access only the mailbox of the invoking turn, including during construction.
/// The private builtins adapter maps negative statuses to `MailboxError`.
/// # Safety
/// The compiler lends the active invocation for the duration of this call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_mailbox_limits(
    state: *const crate::coro_state::HewCoroState,
    operation: i64,
    capacity: i64,
    waiters: i64,
) -> i64 {
    // SAFETY: generated code retains its current actor invocation.
    let Some(state) = (unsafe { state.as_ref() }) else {
        return -1;
    };
    crate::lifetime::live_actors::with_live_incarnation(state.execution().actor_turn, |actor| {
        // SAFETY: the incarnation pin retains the mailbox during the change.
        let mailbox = unsafe { &*actor.actor().mailbox.cast::<HewMailbox>() };
        mailbox.control(operation, capacity, waiters)
    })
    .unwrap_or(-1)
}

impl HewMailbox {
    fn control(&self, operation: i64, capacity: i64, waiters: i64) -> i64 {
        if self.is_closed() {
            return -1;
        }
        let (current_capacity, current_waiters) = self.limits();
        if current_capacity == 0 {
            return -2;
        }
        match operation {
            4 => return i64::from(current_capacity),
            5 => return i64::from(current_waiters),
            1..=3 => {}
            _ => return -1,
        }
        if operation != 2 && !(1..=i64::from(i32::MAX)).contains(&capacity) {
            return -3;
        }
        if operation != 1 && !(0..=i64::from(i32::MAX)).contains(&waiters) {
            return -4;
        }
        if operation == 2 {
            self.set_waiters(u32::try_from(waiters).expect("validated waiter bound"));
        } else {
            self.resize(
                u32::try_from(capacity).expect("validated capacity"),
                (operation == 3).then(|| u32::try_from(waiters).expect("validated waiter bound")),
            );
        }
        0
    }
}

/// Return the mailbox capacity. Returns `0` for unbounded mailboxes.
///
/// # Safety
///
/// `mb` must be a valid mailbox pointer.
pub unsafe extern "C" fn hew_mailbox_capacity(mb: *const HewMailbox) -> usize {
    cabi_guard!(mb.is_null(), 0);
    // SAFETY: Caller guarantees `mb` is valid.
    let cap = unsafe { &*mb }.capacity();
    usize::try_from(cap).unwrap_or(0)
}

// ── Cleanup ─────────────────────────────────────────────────────────────

/// Undispatched system-lane signals discarded by mailbox teardown, process-wide.
///
/// Mailbox teardown is the one place that destroys system-lane state, and it is
/// reachable from user-declarable actor teardown (`hew_actor_free` →
/// `free_actor_resources_*` → [`hew_mailbox_free`]). What made that reachability
/// a defect was that the discard was SILENT: a capability holder could tear an
/// actor down and every still-queued `Exit`/`Down`/supervisor signal simply
/// vanished with no record anywhere. Counting and naming each one is what turns
/// it into an accounted teardown — see [`retire_pending_sys_lane`].
static SYS_LANE_SIGNALS_RETIRED: AtomicUsize = AtomicUsize::new(0);

/// Read the process-wide count of system-lane signals discarded by teardown.
#[cfg_attr(
    not(test),
    allow(
        dead_code,
        reason = "teardown accounting readout is asserted on by the mailbox regressions"
    )
)]
pub(crate) fn sys_lane_signals_retired() -> usize {
    SYS_LANE_SIGNALS_RETIRED.load(Ordering::Acquire)
}

/// Retire the undispatched system queue, then release the queue's sentinel.
///
/// The scheduler is the only legitimate consumer of the system queue. Once a
/// mailbox is being destroyed there is no consumer left, so anything queued is
/// lost by construction — but it must not be lost QUIETLY. Every node is
/// decoded through the closed [`HewSysMsg`] namespace, counted in
/// [`SYS_LANE_SIGNALS_RETIRED`], and named on stderr before it is freed, so the
/// loss is observable to whoever is looking at the run rather than invisible.
///
/// A raw value the closed namespace refuses is reported as `unknown`: teardown
/// is not a place to start trusting an undecodable discriminant, and a silent
/// skip would re-open the exact hole this exists to close.
///
/// # Safety
///
/// The caller must own `mailbox` exclusively (teardown), so the single-consumer
/// contract on `sys_queue` is satisfied.
unsafe fn retire_pending_sys_lane(mailbox: &HewMailbox) -> usize {
    let mut retired = 0usize;
    loop {
        // SAFETY: teardown owns the mailbox exclusively, so this frame is the
        // sole consumer for the duration of the drain; yield and retry through
        // any transient mid-link producer gap.
        let node = unsafe { mailbox.sys_queue.dequeue_draining() };
        if node.is_null() {
            break;
        }
        // SAFETY: `try_dequeue` transferred exclusive ownership of `node`.
        let raw = unsafe { (*node).msg_type };
        let name = HewSysMsg::from_raw(raw).map_or("unknown", HewSysMsg::name);
        eprintln!(
            "[mailbox] warning: discarding undispatched system signal {name} ({raw}) \
             at mailbox teardown (mailbox {mailbox:p})"
        );
        retired += 1;
        // SAFETY: exclusive ownership was transferred by the dequeue.
        unsafe { hew_msg_node_free(node) };
    }
    if retired > 0 {
        SYS_LANE_SIGNALS_RETIRED.fetch_add(retired, Ordering::AcqRel);
    }
    // Release the queue's stable stub sentinel (the drain above left the queue
    // empty, so this frees the sentinel and nothing else).
    // SAFETY: exclusive teardown ownership, as above.
    unsafe { mailbox.sys_queue.drain_and_free() };
    retired
}

/// Free the mailbox, draining and freeing all remaining messages.
///
/// # Safety
///
/// `mb` must have been returned by [`hew_mailbox_new`] or
/// [`hew_mailbox_new_bounded`]. The caller must exclude new users and wait for
/// existing users to release ownership. A terminal-reclaim owner may still be
/// unlocking after publishing its release; this call waits for that tail.
/// `mb` must not be used after this call.
pub unsafe extern "C" fn hew_mailbox_free(mb: *mut HewMailbox) {
    cabi_guard!(mb.is_null());

    // Activation ownership is released under this lock so terminal producers
    // cannot miss the final drain. Finish that owner's unlock before taking
    // exclusive ownership of the mailbox allocation.
    // SAFETY: the caller retains the allocation and excludes new users.
    drop(unsafe { &*mb }.terminal_reclaiming.lock_or_recover());

    // SAFETY: the caller returns the constructor's one owning reference.
    let mailbox = unsafe { Arc::from_raw(mb) };
    // Defensive close also detaches any registered producers before the
    // queues drain. A racing weak upgrade can no longer promote a waiter.
    // SAFETY: the caller excludes new users and this reference pins the queues.
    unsafe { close_mailbox(mb, ADMISSION_CLOSED) };

    {
        let mut q = mailbox.slow_path.lock_or_recover();
        while let Some(node) = q.user_queue.pop_front() {
            // SAFETY: Each node was allocated by `msg_node_alloc`.
            unsafe { hew_msg_node_free(node) };
        }
    }

    // Drain lock-free user queue (stable stub + any remaining nodes).
    // SAFETY: No concurrent access — mailbox is exclusively owned.
    unsafe { mailbox.user_fast.drain_and_free() };

    // Retire the system queue (stable stub + any remaining nodes): accounted
    // and named, never a silent discard.
    // SAFETY: No concurrent access — mailbox is exclusively owned.
    let _ = unsafe { retire_pending_sys_lane(&mailbox) };
}

// ── Tests ───────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::execution_context::{HewExecutionContext, TestExecutionContext};

    #[test]
    fn live_limits_preserve_each_other_and_refuse_invalid_or_closed_changes() {
        // SAFETY: the fixture owns each mailbox until its final access.
        unsafe {
            let mb = hew_mailbox_new_bounded(3);
            let mailbox = &*mb;
            assert_eq!(mailbox.limits(), (3, 3));
            assert_eq!(mailbox.control(1, 5, 0), 0);
            assert_eq!(mailbox.limits(), (5, 3));
            assert_eq!(mailbox.control(2, 0, 1), 0);
            assert_eq!(mailbox.limits(), (5, 1));
            assert_eq!(mailbox.control(3, 0, 9), -3);
            assert_eq!(mailbox.control(3, 2, -1), -4);
            assert_eq!(mailbox.limits(), (5, 1));
            assert_eq!(mailbox.control(3, 2, 0), 0);
            assert_eq!(mailbox.limits(), (2, 0));
            mailbox_close(mb);
            assert_eq!(mailbox.control(3, 4, 7), -1);
            assert_eq!(mailbox.limits(), (2, 0));
            hew_mailbox_free(mb);

            let mb = hew_mailbox_new();
            assert_eq!((*mb).control(3, 4, 7), -2);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn native_and_cooperative_senders_share_fifo_across_wake_and_cancellation() {
        // SAFETY: the fixture pins each mailbox and registration through its
        // final admission or cancellation. Only this thread consumes nodes.
        unsafe {
            for cancel in [false, true] {
                let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
                let mailbox = &*mb;
                mailbox.set_waiters(3);
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
                let (ready, waker) = crate::wake::blocking::Readiness::new();
                let mut first = CapacityRegistration::new(Arc::new(waker));
                first.subscribe(mailbox);
                let env = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let attempt = |entry: &mut CapacityRegistration| {
                    reserve_registered_request(
                        mailbox,
                        2,
                        env,
                        ptr::null_mut(),
                        true,
                        false,
                        crate::actor_caller::local_sender(),
                        Some(entry),
                    )
                };
                assert!(matches!(attempt(&mut first), Err(SendOutcome::WouldWait)));
                let tell = |message| {
                    let slot = crate::read_slot::hew_read_slot_new();
                    let (rc, _) =
                        mailbox_await_send(mb, message, ptr::null_mut(), 0, ptr::null_mut(), slot);
                    assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
                    slot
                };
                let second = tell(3);
                let take = |message| {
                    let node = hew_mailbox_try_recv(mb);
                    assert!(!node.is_null());
                    assert_eq!((*node).msg_type, message);
                    hew_msg_node_free(node);
                };
                take(1);
                assert!(ready.take_ready());
                assert_eq!(
                    crate::read_slot::hew_read_slot_status(second),
                    0,
                    "a cooperative sender passed the notified native head"
                );
                // The native sender has not polled yet. Even a fresh arrival
                // that sees the vacancy must join behind the other two.
                let third = tell(4);
                if cancel {
                    first.release();
                    hew_msg_envelope_release(env);
                } else {
                    let admission = attempt(&mut first).unwrap();
                    mailbox.resize(2, None);
                    assert_eq!(crate::read_slot::hew_read_slot_status(second), 0);
                    assert!(matches!(admission.publish(), SendOutcome::Enqueued));
                    take(2);
                }
                assert_eq!(
                    crate::read_slot::hew_read_slot_status(second),
                    ReadStatus::Data as i32
                );
                take(3);
                assert_eq!(
                    crate::read_slot::hew_read_slot_status(third),
                    ReadStatus::Data as i32
                );
                take(4);
                crate::read_slot::hew_read_slot_free(second);
                crate::read_slot::hew_read_slot_free(third);
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn cooperative_waits_survive_a_queue_above_its_new_capacity() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this test retains the creator references and drains the
        // mailbox before freeing it. A parked ask owns the sender reference.
        unsafe {
            let mb = hew_mailbox_new_with_policy(3, HewOverflowPolicy::Block);
            for msg in 1..=2 {
                assert_eq!(hew_mailbox_send(mb, msg, ptr::null_mut(), 0), 0);
            }
            (*mb).resize(1, None);
            let slot = crate::read_slot::hew_read_slot_new();
            assert_eq!(
                mailbox_await_send(mb, 3, ptr::null_mut(), 0, ptr::null_mut(), slot).0,
                MAILBOX_AWAIT_SEND_SUSPEND
            );
            let reply = crate::reply_channel::hew_reply_channel_new();
            crate::reply_channel::hew_reply_channel_retain(reply);
            assert_eq!(
                mailbox_send_with_reply_cooperative(
                    mb,
                    4,
                    ptr::null_mut(),
                    0,
                    reply.cast(),
                    crate::actor_caller::local_sender(),
                ),
                0
            );
            for expected in 1..=4 {
                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                assert_eq!((*node).msg_type, expected);
                if expected == 1 {
                    assert_eq!(crate::read_slot::hew_read_slot_status(slot), 0);
                }
                hew_msg_node_free(node);
            }
            crate::read_slot::hew_read_slot_free(slot);
            crate::reply_channel::hew_reply_channel_free(reply);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn foreign_sender_keeps_its_place_ahead_of_a_cooperative_sender_after_shrink() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: only the fixture dequeues. It joins the foreign sender
        // before releasing the mailbox and owns the read slot through delivery.
        unsafe {
            let mb = hew_mailbox_new_with_policy(3, HewOverflowPolicy::Block);
            for message in 1..=2 {
                assert_eq!(hew_mailbox_send(mb, message, ptr::null_mut(), 0), 0);
            }
            (*mb).resize(1, None);
            let (_hook, entered, release) = BlockPreWaitHookGuard::install(mb);
            let target = crate::send_ptr::SendPtr::new(mb);
            let producer = std::thread::spawn(move || {
                hew_mailbox_send(target.as_ptr(), 3, ptr::null_mut(), 0)
            });
            entered.wait();
            release.wait();
            let slot = crate::read_slot::hew_read_slot_new();
            assert_eq!(
                mailbox_await_send(mb, 4, ptr::null_mut(), 0, ptr::null_mut(), slot).0,
                MAILBOX_AWAIT_SEND_SUSPEND
            );
            let take = |expected| {
                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                assert_eq!((*node).msg_type, expected);
                hew_msg_node_free(node);
            };
            take(1);
            take(2);
            assert_eq!(crate::read_slot::hew_read_slot_status(slot), 0);
            assert_eq!(producer.join().unwrap(), 0);
            take(3);
            assert_eq!(
                crate::read_slot::hew_read_slot_status(slot),
                ReadStatus::Data as i32
            );
            take(4);
            crate::read_slot::hew_read_slot_free(slot);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn copied_submissions_follow_the_overflow_policy_after_shrink() {
        // SAFETY: each mailbox is private and receives only empty messages.
        unsafe {
            for policy in [HewOverflowPolicy::DropNew, HewOverflowPolicy::DropOld] {
                let mb = hew_mailbox_new_with_policy(3, policy);
                for message in 1..=2 {
                    assert_eq!(hew_mailbox_send(mb, message, ptr::null_mut(), 0), 0);
                }
                (*mb).resize(1, None);
                let outcome = hew_mailbox_send_fire_and_forget(
                    mb,
                    3,
                    ptr::null_mut(),
                    0,
                    crate::actor_caller::local_sender(),
                );
                let kept = if policy == HewOverflowPolicy::DropNew {
                    assert!(matches!(outcome, SendOutcome::Dropped));
                    [1, 2]
                } else {
                    assert!(matches!(outcome, SendOutcome::DroppedOld));
                    [2, 3]
                };
                assert_eq!(hew_mailbox_len(mb), 2);
                for expected in kept {
                    let node = hew_mailbox_try_recv(mb);
                    assert!(!node.is_null());
                    assert_eq!((*node).msg_type, expected);
                    hew_msg_node_free(node);
                }
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn cooperative_waiter_limit_and_detachment() {
        // SAFETY: the test owns both creator slots and the mailbox through close.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
            let a = crate::read_slot::hew_read_slot_new();
            let b = crate::read_slot::hew_read_slot_new();
            let park = |slot| mailbox_await_send(mb, 2, ptr::null_mut(), 0, ptr::null_mut(), slot);
            let (status, first) = park(a);
            assert_eq!(status, MAILBOX_AWAIT_SEND_SUSPEND);
            assert_eq!(park(b), (HewError::ErrMailboxFull as i32, 0));
            mailbox_detach_await_send(mb, first);
            assert_eq!(park(b).0, MAILBOX_AWAIT_SEND_SUSPEND);
            mailbox_detach_await_send(mb, first);
            assert_eq!(park(a), (HewError::ErrMailboxFull as i32, 0));
            mailbox_close(mb);
            crate::read_slot::hew_read_slot_free(a);
            crate::read_slot::hew_read_slot_free(b);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn cooperative_block_sender_is_admitted_and_signalled_after_dequeue() {
        // SAFETY: this test exclusively owns the mailbox.
        let mb = unsafe { hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block) };
        assert!(!mb.is_null());
        // SAFETY: mailbox and zero-sized payload are valid.
        assert_eq!(unsafe { hew_mailbox_send(mb, 1, ptr::null_mut(), 0) }, 0);
        let slot = crate::read_slot::hew_read_slot_new();
        let (rc, id) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 2, ptr::null_mut(), 0, ptr::null_mut(), slot) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
        assert_ne!(id, 0, "a suspended registration must mint a non-zero id");
        // SAFETY: the creator reference keeps the slot live.
        assert_eq!(unsafe { crate::read_slot::hew_read_slot_status(slot) }, 0);

        // SAFETY: this test is the mailbox's sole consumer.
        let first = unsafe { hew_mailbox_try_recv(mb) };
        assert!(!first.is_null());
        // SAFETY: dequeue transferred exclusive ownership of the first node.
        unsafe {
            assert_eq!((*first).msg_type, 1);
            hew_msg_node_free(first);
        }
        assert_eq!(
            // SAFETY: the creator reference keeps the deposited slot live.
            unsafe { crate::read_slot::hew_read_slot_status(slot) },
            ReadStatus::Data as i32
        );

        // SAFETY: this test is the mailbox's sole consumer.
        let second = unsafe { hew_mailbox_try_recv(mb) };
        assert!(!second.is_null());
        // SAFETY: dequeue transferred exclusive ownership of the second node;
        // this test retains the slot and mailbox creator ownership.
        unsafe {
            assert_eq!((*second).msg_type, 2);
            hew_msg_node_free(second);
            crate::read_slot::hew_read_slot_free(slot);
            mailbox_close(mb);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn cooperative_block_sender_is_released_and_signalled_on_close() {
        // SAFETY: this test exclusively owns the mailbox.
        let mb = unsafe { hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block) };
        // SAFETY: mailbox and zero-sized payload are valid.
        assert_eq!(unsafe { hew_mailbox_send(mb, 1, ptr::null_mut(), 0) }, 0);
        let slot = crate::read_slot::hew_read_slot_new();
        let (rc, _id) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 2, ptr::null_mut(), 0, ptr::null_mut(), slot) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
        // SAFETY: this test owns the mailbox; close drains and deposits the waiter slot.
        unsafe { mailbox_close(mb) };
        assert_eq!(
            // SAFETY: the creator reference keeps the deposited slot live.
            unsafe { crate::read_slot::hew_read_slot_status(slot) },
            ReadStatus::Error as i32
        );
        // SAFETY: this test retains the slot and mailbox creator ownership.
        unsafe {
            crate::read_slot::hew_read_slot_free(slot);
            hew_mailbox_free(mb);
        }
    }

    /// A stale detach must not remove a registration that
    /// happens to reuse a freed read-slot address. The first registration's
    /// owner detaches by id, releasing the mailbox's retained slot ref while
    /// the test's own creator ref keeps the allocation (and its address)
    /// alive — standing in for whatever legitimately kept the address live
    /// for the next registration. A second registration then parks on the
    /// exact same address. A late or duplicated detach carrying the first
    /// registration's (now-stale) id must remove nothing, even though a
    /// `waiter.slot == slot` match would find the second registration.
    #[test]
    fn detach_by_id_ignores_a_registration_that_reused_the_freed_slot_address() {
        // SAFETY: this test exclusively owns the mailbox.
        let mb = unsafe { hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block) };
        // SAFETY: mailbox and zero-sized payload are valid.
        assert_eq!(unsafe { hew_mailbox_send(mb, 1, ptr::null_mut(), 0) }, 0);

        let slot = crate::read_slot::hew_read_slot_new();
        let (rc, first_id) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 2, ptr::null_mut(), 0, ptr::null_mut(), slot) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
        assert_ne!(
            first_id, 0,
            "a suspended registration must mint a non-zero id"
        );

        // The first registration's owner gives up and detaches by id. This
        // releases the mailbox's retained slot ref; the test's own creator
        // ref is what keeps `slot`'s address live for reuse below.
        // SAFETY: `mb` is live and `first_id` names the just-created waiter.
        unsafe { mailbox_detach_await_send(mb, first_id) };

        // A second registration reuses the exact same slot address.
        let (rc, second_id) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 3, ptr::null_mut(), 0, ptr::null_mut(), slot) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
        assert_ne!(
            first_id, second_id,
            "registration ids must never repeat within a process"
        );

        // The stale first-registration id arrives again (a late or duplicated
        // detach). By id, it names nothing live and must remove nothing.
        // SAFETY: `mb` is live; `first_id` is a stale (already-detached) id.
        unsafe { mailbox_detach_await_send(mb, first_id) };

        // SAFETY: this test exclusively owns the mailbox for inspection.
        let mailbox = unsafe { &*mb };
        let guard = mailbox.waiters.lock_or_recover();
        let Some(Waiter::Cooperative(waiter)) = guard.fifo.front() else {
            panic!("expected a cooperative waiter")
        };
        assert_eq!(
            guard.fifo.len(),
            1,
            "the second registration must remain parked"
        );
        assert_eq!(
            waiter.id, second_id,
            "the surviving waiter must be the second registration, named by its own id"
        );
        assert!(
            waiter.slot == slot,
            "the surviving waiter's slot equals the first registration's freed \
             address — matching on that address (the pre-fix behaviour) would \
             have found and removed this waiter instead of leaving it alone"
        );
        drop(guard);

        // SAFETY: this test owns the mailbox; close drains and deposits the
        // surviving waiter's slot before the creator ref is freed.
        unsafe { mailbox_close(mb) };
        // SAFETY: this test retains the slot and mailbox creator ownership.
        unsafe {
            crate::read_slot::hew_read_slot_free(slot);
            hew_mailbox_free(mb);
        }
    }

    /// Positive control for [`detach_by_id_ignores_a_registration_that_reused_the_freed_slot_address`]:
    /// with two distinct live registrations at two distinct addresses,
    /// detaching by one's id removes exactly that one and leaves the other
    /// parked.
    #[test]
    fn detach_by_id_removes_exactly_the_registering_waiter() {
        // SAFETY: this test exclusively owns the mailbox.
        let mb = unsafe { hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block) };
        // SAFETY: this fixture exercises two concurrent waiters on one queued slot.
        unsafe { (*mb).set_waiters(2) };
        // SAFETY: mailbox and zero-sized payload are valid.
        assert_eq!(unsafe { hew_mailbox_send(mb, 1, ptr::null_mut(), 0) }, 0);

        let slot_a = crate::read_slot::hew_read_slot_new();
        let (rc, id_a) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 2, ptr::null_mut(), 0, ptr::null_mut(), slot_a) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);

        let slot_b = crate::read_slot::hew_read_slot_new();
        let (rc, id_b) =
            // SAFETY: mailbox and slot remain live through waiter resolution.
            unsafe { mailbox_await_send(mb, 3, ptr::null_mut(), 0, ptr::null_mut(), slot_b) };
        assert_eq!(rc, MAILBOX_AWAIT_SEND_SUSPEND);
        assert_ne!(id_a, id_b);

        // SAFETY: `mb` is live and `id_a` names the first waiter.
        unsafe { mailbox_detach_await_send(mb, id_a) };

        // SAFETY: this test exclusively owns the mailbox for inspection.
        let mailbox = unsafe { &*mb };
        let guard = mailbox.waiters.lock_or_recover();
        let Some(Waiter::Cooperative(waiter)) = guard.fifo.front() else {
            panic!("expected a cooperative waiter")
        };
        assert_eq!(
            guard.fifo.len(),
            1,
            "exactly the named registration must be removed"
        );
        assert_eq!(
            waiter.id, id_b,
            "the untouched registration must remain parked"
        );
        drop(guard);

        // SAFETY: `slot_a`'s waiter was removed by detach and freed its own
        // retained ref; this test's creator ref is the last owner.
        unsafe { crate::read_slot::hew_read_slot_free(slot_a) };
        // SAFETY: this test owns the mailbox; close drains and deposits the
        // surviving waiter's slot before its creator ref is freed.
        unsafe { mailbox_close(mb) };
        // SAFETY: this test retains the slot and mailbox creator ownership.
        unsafe {
            crate::read_slot::hew_read_slot_free(slot_b);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn cancelled_cooperative_ask_releases_one_waiter_before_dequeue() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this fixture is the only consumer. Each parked node takes
        // the sender reference and cancellation retires it before teardown.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
            for _ in 0..2 {
                let channel = crate::reply_channel::hew_reply_channel_new();
                crate::reply_channel::hew_reply_channel_retain(channel);
                assert_eq!(
                    mailbox_send_with_reply_cooperative(
                        mb,
                        2,
                        ptr::null_mut(),
                        0,
                        channel.cast(),
                        crate::actor_caller::local_sender()
                    ),
                    0
                );
                crate::reply_channel::hew_reply_channel_cancel(channel);
                crate::reply_channel::hew_reply_channel_cancel(channel);
                crate::reply_channel::hew_reply_channel_free(channel);
            }
            hew_msg_node_free(hew_mailbox_try_recv(mb));
            assert!(hew_mailbox_try_recv(mb).is_null());
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn cooperative_block_ask_is_admitted_without_a_capacity_wait_slot() {
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this test exclusively owns the mailbox.
        let mb = unsafe { hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block) };
        // SAFETY: mailbox and zero-sized payload are valid.
        assert_eq!(unsafe { hew_mailbox_send(mb, 1, ptr::null_mut(), 0) }, 0);
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());
        // Mirror ask submission's sender-side reference transferred into the
        // pending node; the test keeps the creator ref until teardown.
        // SAFETY: the creator reference keeps the channel live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(channel) };
        assert_eq!(
            // SAFETY: mailbox, zero-sized payload, and retained channel are valid.
            unsafe {
                mailbox_send_with_reply_cooperative(
                    mb,
                    2,
                    ptr::null_mut(),
                    0,
                    channel.cast(),
                    crate::actor_caller::local_sender(),
                )
            },
            HewError::Ok as i32
        );

        // SAFETY: this test is the mailbox's sole consumer.
        let first = unsafe { hew_mailbox_try_recv(mb) };
        assert!(!first.is_null());
        // SAFETY: dequeue transferred exclusive ownership of the first node.
        unsafe {
            assert_eq!((*first).msg_type, 1);
            hew_msg_node_free(first);
        }

        // SAFETY: this test is the mailbox's sole consumer.
        let second = unsafe { hew_mailbox_try_recv(mb) };
        assert!(!second.is_null());
        // SAFETY: dequeue transferred exclusive ownership of the second node;
        // this test retains the channel and mailbox creator ownership.
        unsafe {
            assert_eq!((*second).msg_type, 2);
            assert_eq!((*second).reply_channel, channel.cast());
            hew_msg_node_free(second);
            crate::reply_channel::hew_reply_channel_free(channel);
            mailbox_close(mb);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn new_mailbox_is_empty() {
        // SAFETY: test owns the mailbox exclusively.
        unsafe {
            let mb = hew_mailbox_new();
            assert_eq!(hew_mailbox_has_messages(mb), 0);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn unbounded_mailbox_with_policy_uses_lock_free_fast_path() {
        // SAFETY: test owns each mailbox exclusively.
        unsafe {
            for policy in [
                HewOverflowPolicy::Block,
                HewOverflowPolicy::DropNew,
                HewOverflowPolicy::DropOld,
                HewOverflowPolicy::Fail,
                HewOverflowPolicy::Coalesce,
            ] {
                let mb = hew_mailbox_new_with_policy(0, policy);
                assert!(!mb.is_null());
                assert_eq!((*mb).capacity(), -1);
                assert!(!(*mb).use_slow_path);
                let val: i32 = 99;
                let rc =
                    hew_mailbox_send(mb, 7, (&raw const val).cast_mut().cast(), size_of::<i32>());
                assert_eq!(rc, 0);
                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                assert_eq!(*((*node).data.cast::<i32>()), 99);
                hew_msg_node_free(node);
                hew_mailbox_free(mb);
            }

            let bounded_block = hew_mailbox_new_with_policy(2, HewOverflowPolicy::Block);
            assert!(!bounded_block.is_null());
            assert!((*bounded_block).use_slow_path);
            hew_mailbox_free(bounded_block);
        }
    }

    #[test]
    fn send_and_recv_one() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let val: i32 = 42;
            let rc = hew_mailbox_send(mb, 1, (&raw const val).cast_mut().cast(), size_of::<i32>());
            assert_eq!(rc, 0);
            assert_eq!(hew_mailbox_has_messages(mb), 1);

            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, 1);
            assert_eq!((*node).data_size, size_of::<i32>());
            assert_eq!(*((*node).data.cast::<i32>()), 42);
            hew_msg_node_free(node);

            assert_eq!(hew_mailbox_has_messages(mb), 0);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn bounded_rejects_overflow() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new_bounded(2);
            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();

            assert_eq!(hew_mailbox_send(mb, 0, p, size_of::<i32>()), 0);
            assert_eq!(hew_mailbox_send(mb, 0, p, size_of::<i32>()), 0);
            // Third send should fail.
            assert_eq!(
                hew_mailbox_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrMailboxFull as i32
            );

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn bounded_fast_path_reserves_capacity_atomically() {
        use std::sync::atomic::AtomicBool;
        use std::sync::Barrier;
        use std::thread;

        const CAPACITY: i32 = 1;
        const SENDERS: usize = 16;
        const ROUNDS: usize = 128;

        // SAFETY: the mailbox remains live until every producer has joined, and
        // the main test thread is the only consumer.
        unsafe {
            let mb = hew_mailbox_new_bounded(CAPACITY);
            assert!(!mb.is_null());
            assert!(!(*mb).use_slow_path, "DropNew should use the fast path");

            let shared_mb = Arc::new(AtomicPtr::new(mb));
            let start = Arc::new(Barrier::new(SENDERS + 1));
            let finish = Arc::new(Barrier::new(SENDERS + 1));
            let unexpected_status = Arc::new(AtomicBool::new(false));
            let mut producers = Vec::with_capacity(SENDERS);

            for producer_id in 0..SENDERS {
                let shared_mb = Arc::clone(&shared_mb);
                let start = Arc::clone(&start);
                let finish = Arc::clone(&finish);
                let unexpected_status = Arc::clone(&unexpected_status);
                producers.push(thread::spawn(move || {
                    let payload = i32::try_from(producer_id).expect("producer id fits in i32");
                    for _ in 0..ROUNDS {
                        start.wait();
                        // SAFETY: the mailbox outlives this producer; the payload
                        // is readable until the send finishes copying it.
                        let rc = hew_mailbox_try_send(
                            shared_mb.load(Ordering::Relaxed),
                            0,
                            (&raw const payload).cast_mut().cast(),
                            size_of::<i32>(),
                        );
                        if rc != HewError::Ok as i32 && rc != HewError::ErrMailboxFull as i32 {
                            unexpected_status.store(true, Ordering::Relaxed);
                        }
                        finish.wait();
                    }
                }));
            }

            let mut max_len = 0;
            let mut count_mismatch = false;
            for _ in 0..ROUNDS {
                start.wait();
                finish.wait();

                let len = hew_mailbox_len(mb);
                max_len = max_len.max(len);

                let mut drained = 0;
                loop {
                    let node = hew_mailbox_try_recv(mb);
                    if node.is_null() {
                        break;
                    }
                    drained += 1;
                    hew_msg_node_free(node);
                }
                count_mismatch |= drained != len;
            }

            for producer in producers {
                producer.join().expect("producer thread panicked");
            }

            let high_water_mark = (*mb).high_water_mark.load(Ordering::Relaxed);
            hew_mailbox_free(mb);

            assert!(
                !unexpected_status.load(Ordering::Relaxed),
                "send returned an unexpected status"
            );
            assert!(!count_mismatch, "mailbox count diverged from queued nodes");
            assert!(
                max_len <= usize::try_from(CAPACITY).expect("positive capacity fits in usize"),
                "bounded fast-path mailbox reached length {max_len} with capacity {CAPACITY}"
            );
            assert!(
                high_water_mark <= i64::from(CAPACITY),
                "bounded fast-path mailbox high-water mark {high_water_mark} exceeded capacity {CAPACITY}"
            );
        }
    }

    /// Concurrent producers must respect the one available slot. With no
    /// consumer, each policy has exact eviction, rejection and drop counts.
    #[test]
    fn bounded_slow_path_copy_admission_never_overshoots_capacity() {
        use std::sync::Barrier;
        use std::thread;

        const SENDERS: usize = 16;

        let _guard = crate::runtime_test_guard();
        for (policy, is_coalesce) in [
            (HewOverflowPolicy::Block, false),
            (HewOverflowPolicy::DropOld, false),
            (HewOverflowPolicy::Coalesce, true),
        ] {
            MESSAGE_DROP_COUNT.store(0, Ordering::SeqCst);
            // SAFETY: this test retains the mailbox until all producers join
            // and is its only consumer.
            unsafe {
                let mb = if is_coalesce {
                    let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
                    hew_mailbox_set_coalesce_config(mb, None, HewOverflowPolicy::DropOld);
                    mb
                } else {
                    hew_mailbox_new_with_policy(1, policy)
                };
                hew_mailbox_set_message_drop_fn(mb, Some(message_test_drop_glue));

                let start = Arc::new(Barrier::new(SENDERS + 1));
                let successes = Arc::new(AtomicUsize::new(0));
                let rejects = Arc::new(AtomicUsize::new(0));
                let mut producers = Vec::with_capacity(SENDERS);
                for producer in 0..SENDERS {
                    let start = Arc::clone(&start);
                    let successes = Arc::clone(&successes);
                    let rejects = Arc::clone(&rejects);
                    let mb_send = crate::send_ptr::SendPtr::new(mb);
                    producers.push(thread::spawn(move || {
                        let mb_send = mb_send;
                        let value = i32::try_from(producer).expect("producer fits i32");
                        start.wait();
                        // SAFETY: the owner joins every producer before free.
                        let rc = hew_mailbox_try_send(
                            mb_send.as_ptr(),
                            i32::try_from(producer).expect("producer fits i32"),
                            (&raw const value).cast_mut().cast(),
                            size_of::<i32>(),
                        );
                        if rc == HewError::Ok as i32 {
                            successes.fetch_add(1, Ordering::SeqCst);
                        } else {
                            assert_eq!(rc, HewError::ErrMailboxFull as i32);
                            rejects.fetch_add(1, Ordering::SeqCst);
                        }
                    }));
                }

                start.wait();
                for producer in producers {
                    producer.join().expect("producer panicked");
                }

                assert_eq!(hew_mailbox_len(mb), 1, "{policy:?} queue length");
                assert_eq!(
                    (*mb).high_water_mark.load(Ordering::Acquire),
                    1,
                    "{policy:?} high-water mark"
                );
                match policy {
                    HewOverflowPolicy::Block => {
                        assert_eq!(successes.load(Ordering::SeqCst), 1);
                        assert_eq!(rejects.load(Ordering::SeqCst), SENDERS - 1);
                        assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 0);
                    }
                    HewOverflowPolicy::DropOld | HewOverflowPolicy::Coalesce => {
                        assert_eq!(successes.load(Ordering::SeqCst), SENDERS);
                        assert_eq!(rejects.load(Ordering::SeqCst), 0);
                        assert_eq!(
                            MESSAGE_DROP_COUNT.load(Ordering::SeqCst),
                            SENDERS - 1,
                            "{policy:?} must release each evicted copy payload once"
                        );
                    }
                    HewOverflowPolicy::DropNew | HewOverflowPolicy::Fail => unreachable!(),
                }

                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                hew_msg_node_free(node);
                assert_eq!(
                    MESSAGE_DROP_COUNT.load(Ordering::SeqCst),
                    if matches!(policy, HewOverflowPolicy::Block) {
                        1
                    } else {
                        SENDERS
                    },
                    "{policy:?} must release the surviving payload once"
                );
                hew_mailbox_free(mb);
            }
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn bounded_slow_path_alias_admission_never_overshoots_capacity() {
        use std::sync::Barrier;
        use std::thread;

        const SENDERS: usize = 16;

        let _guard = crate::runtime_test_guard();
        for (policy, is_coalesce) in [
            (HewOverflowPolicy::Block, false),
            (HewOverflowPolicy::DropOld, false),
            (HewOverflowPolicy::Coalesce, true),
        ] {
            ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
            // SAFETY: mailbox and every allocated envelope remain live until
            // the joined producers and final drain complete.
            unsafe {
                let mb = if is_coalesce {
                    let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
                    hew_mailbox_set_coalesce_config(
                        mb,
                        Some(unkeyed_message),
                        HewOverflowPolicy::DropOld,
                    );
                    mb
                } else {
                    hew_mailbox_new_with_policy(1, policy)
                };
                let start = Arc::new(Barrier::new(SENDERS + 1));
                let successes = Arc::new(AtomicUsize::new(0));
                let rejects = Arc::new(AtomicUsize::new(0));
                let mut producers = Vec::with_capacity(SENDERS);
                for producer in 0..SENDERS {
                    let start = Arc::clone(&start);
                    let successes = Arc::clone(&successes);
                    let rejects = Arc::clone(&rejects);
                    let mb_send = crate::send_ptr::SendPtr::new(mb);
                    producers.push(thread::spawn(move || {
                        let mb_send = mb_send;
                        let payload = alloc_test_payload(&[u8::try_from(producer).unwrap_or(0)]);
                        // SAFETY: this producer transfers its envelope to the
                        // send state machine exactly once.
                        let env = hew_msg_envelope_new(payload, 1, Some(envelope_test_drop_glue));
                        assert!(!env.is_null());
                        start.wait();
                        // SAFETY: mailbox outlives the joined producer.
                        let outcome = try_admit_native_request(
                            &*mb_send.as_ptr(),
                            i32::try_from(producer).expect("producer fits i32"),
                            env,
                            ptr::null_mut(),
                            false,
                            crate::actor_caller::local_sender(),
                        );
                        match outcome {
                            SendOutcome::Enqueued => {
                                successes.fetch_add(1, Ordering::SeqCst);
                            }
                            // A refusal hands the message back, so this
                            // producer owns the release.
                            SendOutcome::Failed | SendOutcome::WouldWait => {
                                hew_msg_envelope_release(env);
                                rejects.fetch_add(1, Ordering::SeqCst);
                            }
                            _ => panic!("a full queue either admits or refuses"),
                        }
                    }));
                }

                start.wait();
                for producer in producers {
                    producer.join().expect("producer panicked");
                }

                assert_eq!(hew_mailbox_len(mb), 1, "{policy:?} queue length");
                assert_eq!(
                    (*mb).high_water_mark.load(Ordering::Acquire),
                    1,
                    "{policy:?} high-water mark"
                );
                match policy {
                    HewOverflowPolicy::Block => {
                        assert_eq!(successes.load(Ordering::SeqCst), 1);
                        assert_eq!(rejects.load(Ordering::SeqCst), SENDERS - 1);
                    }
                    HewOverflowPolicy::DropOld | HewOverflowPolicy::Coalesce => {
                        assert_eq!(successes.load(Ordering::SeqCst), SENDERS);
                        assert_eq!(rejects.load(Ordering::SeqCst), 0);
                    }
                    HewOverflowPolicy::DropNew | HewOverflowPolicy::Fail => unreachable!(),
                }
                assert_eq!(
                    ENVELOPE_DROP_COUNT.load(Ordering::SeqCst),
                    SENDERS - 1,
                    "{policy:?} must release every rejected or evicted alias once"
                );

                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                hew_msg_node_free(node);
                assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), SENDERS);
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn bounded_fast_path_releases_capacity_reservation_on_oom() {
        // SAFETY: test owns the mailbox exclusively; null data with zero size is valid.
        unsafe {
            let mb = hew_mailbox_new_bounded(1);
            assert!(!mb.is_null());

            let fail_guard = fail_mailbox_alloc_on_nth(0);
            assert_eq!(
                hew_mailbox_try_send(mb, 0, ptr::null_mut(), 0),
                HewError::ErrOom as i32
            );
            drop(fail_guard);

            assert_eq!(
                hew_mailbox_len(mb),
                0,
                "allocation failure must release the reserved capacity slot"
            );
            assert_eq!(
                hew_mailbox_try_send(mb, 0, ptr::null_mut(), 0),
                HewError::Ok as i32,
                "the rolled-back slot must be available to the next sender"
            );

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn try_send_bounded() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new_bounded(1);
            let val: i32 = 7;
            let p = (&raw const val).cast_mut().cast();

            assert_eq!(hew_mailbox_try_send(mb, 0, p, size_of::<i32>()), 0);
            assert_eq!(
                hew_mailbox_try_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrMailboxFull as i32
            );

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn try_send_drop_old_policy() {
        // try_send with DropOld should evict the oldest message instead of
        // failing when the mailbox is full.
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new_with_policy(2, HewOverflowPolicy::DropOld);
            let a: i32 = 1;
            let b: i32 = 2;
            let c: i32 = 3;

            // Fill the mailbox.
            assert_eq!(
                hew_mailbox_try_send(mb, 0, (&raw const a).cast_mut().cast(), size_of::<i32>()),
                HewError::Ok as i32
            );
            assert_eq!(
                hew_mailbox_try_send(mb, 0, (&raw const b).cast_mut().cast(), size_of::<i32>()),
                HewError::Ok as i32
            );
            // Full — DropOld should evict a=1 and admit c=3.
            assert_eq!(
                hew_mailbox_try_send(mb, 0, (&raw const c).cast_mut().cast(), size_of::<i32>()),
                HewError::Ok as i32,
                "try_send with DropOld must succeed when full"
            );
            assert_eq!(hew_mailbox_len(mb), 2, "queue length must stay at capacity");

            // Oldest message (a=1) was dropped; b=2 and c=3 remain in order.
            let n1 = hew_mailbox_try_recv(mb);
            assert_eq!(*((*n1).data.cast::<i32>()), 2);
            hew_msg_node_free(n1);

            let n2 = hew_mailbox_try_recv(mb);
            assert_eq!(*((*n2).data.cast::<i32>()), 3);
            hew_msg_node_free(n2);

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn message_drop_consumes_drop_new_payload_exactly_once() {
        let _guard = crate::runtime_test_guard();
        MESSAGE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: test owns the mailbox and both stack payloads for each
        // synchronous send call.
        unsafe {
            let mb = hew_mailbox_new_bounded(1);
            assert!(!mb.is_null());
            hew_mailbox_set_message_drop_fn(mb, Some(message_test_drop_glue));
            let first: i32 = 1;
            let second: i32 = 2;
            assert!(matches!(
                send_with_overflow(
                    &*mb,
                    7,
                    (&raw const first).cast(),
                    size_of::<i32>(),
                    false,
                    ptr::null_mut(),
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Enqueued
            ));
            assert!(matches!(
                send_with_overflow(
                    &*mb,
                    7,
                    (&raw const second).cast(),
                    size_of::<i32>(),
                    false,
                    ptr::null_mut(),
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Dropped
            ));
            assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 1);
            hew_mailbox_free(mb);
            assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 2);
        }
    }

    /// The hot tier counts a declared loss when it happens and a queued
    /// message when terminal reclaim retires it, on the incarnation's own
    /// mailbox; with the tier off neither is counted.
    #[cfg(feature = "profiler")]
    #[test]
    fn hot_tier_counts_declared_and_terminal_losses() {
        struct HotTier;
        impl Drop for HotTier {
            fn drop(&mut self) {
                crate::observe::set_hot_tier_enabled(false);
            }
        }

        // SAFETY: the caller owns `mb` and no activation consumes it.
        unsafe fn fill_then_reclaim(
            mb: *mut HewMailbox,
        ) -> (
            hew_observe_protocol::MailboxStats,
            hew_observe_protocol::MailboxStats,
        ) {
            let payload: i32 = 1;
            let send = || {
                // SAFETY: the stack payload outlives this synchronous send.
                unsafe {
                    send_with_overflow(
                        &*mb,
                        7,
                        (&raw const payload).cast(),
                        size_of::<i32>(),
                        false,
                        ptr::null_mut(),
                        crate::actor_caller::local_sender(),
                    )
                }
            };
            assert!(matches!(send(), SendOutcome::Enqueued));
            assert!(matches!(send(), SendOutcome::Dropped));
            // SAFETY: the caller keeps `mb` live.
            let live = unsafe { (*mb).stats() };
            // SAFETY: nothing else consumes this mailbox.
            unsafe { mailbox_reclaim_queued_terminal(mb) };
            // SAFETY: the caller keeps `mb` live.
            (live, unsafe { (*mb).stats() })
        }

        let _guard = crate::runtime_test_guard();
        let _hot = HotTier;
        // SAFETY: the test owns each mailbox until it frees it.
        unsafe {
            crate::observe::set_hot_tier_enabled(false);
            let mb = hew_mailbox_new_bounded(1);
            let (live, stopped) = fill_then_reclaim(mb);
            assert_eq!((live.dropped_new, stopped.dropped_on_stop), (0, 0));
            hew_mailbox_free(mb);

            crate::observe::set_hot_tier_enabled(true);
            let mb = hew_mailbox_new_bounded(1);
            let (live, stopped) = fill_then_reclaim(mb);
            assert_eq!((live.capacity, live.policy.as_str()), (1, "drop_new"));
            assert_eq!((live.dropped_new, live.dropped_on_stop), (1, 0));
            assert_eq!(
                (
                    stopped.dropped_new,
                    stopped.dropped_old,
                    stopped.coalesced,
                    stopped.dropped_on_stop
                ),
                (1, 0, 0, 1)
            );
            // A later terminal pass finds nothing left to retire.
            mailbox_reclaim_queued_terminal(mb);
            assert_eq!((*mb).stats().dropped_on_stop, 1);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn raw_ingress_allocation_failures_preserve_sender_fields() {
        let _guard = crate::runtime_test_guard();
        MESSAGE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: this test owns the mailbox and payload for every submission.
        unsafe {
            let mb = hew_mailbox_new();
            hew_mailbox_set_message_drop_fn(mb, Some(message_test_drop_glue));
            let payload = 42i32;
            // <= 64B send allocates a single combined envelope (inline SBO + embedded node).
            {
                let failure = fail_mailbox_alloc_on_nth(0);
                assert_eq!(
                    hew_mailbox_try_send(
                        mb,
                        7,
                        (&raw const payload).cast_mut().cast(),
                        size_of::<i32>()
                    ),
                    HewError::ErrOom as i32,
                );
                assert!(!mailbox_alloc_failure_still_armed());
                drop(failure);
                assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 0);
                assert_eq!(hew_mailbox_len(mb), 0);
            }
            // > 64B send allocates external payload buffer + envelope (with embedded node).
            let large_payload = [7u8; 128];
            for allocation in 0..2 {
                let failure = fail_mailbox_alloc_on_nth(allocation);
                assert_eq!(
                    hew_mailbox_try_send(
                        mb,
                        7,
                        (&raw const large_payload).cast_mut().cast(),
                        large_payload.len()
                    ),
                    HewError::ErrOom as i32,
                );
                assert!(!mailbox_alloc_failure_still_armed());
                drop(failure);
                assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 0);
                assert_eq!(hew_mailbox_len(mb), 0);
            }
            assert_eq!(
                hew_mailbox_try_send(
                    mb,
                    7,
                    (&raw const payload).cast_mut().cast(),
                    size_of::<i32>()
                ),
                HewError::Ok as i32,
            );
            hew_mailbox_free(mb);
            assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn raw_ingress_cleanup_precedes_reply_retirement() {
        unsafe extern "C" fn drop_payload(_message: i32, payload: *mut c_void, _size: usize) {
            // SAFETY: the copied payload borrows the caller's retained channel.
            let channel = unsafe { *payload.cast::<*mut crate::reply_channel::HewReplyChannel>() };
            // SAFETY: the caller and queued request both retain this channel.
            let references = unsafe { crate::reply_channel::ref_count_for_test(channel) };
            assert_eq!(references, 2);
        }
        let _guard = crate::runtime_test_guard();
        // SAFETY: this test owns the mailbox and the caller's reply reference.
        unsafe {
            let mb = hew_mailbox_new();
            hew_mailbox_set_message_drop_fn(mb, Some(drop_payload));
            let channel = crate::reply_channel::hew_reply_channel_new();
            crate::reply_channel::hew_reply_channel_retain(channel);
            assert!(matches!(
                send_with_overflow(
                    &*mb,
                    7,
                    (&raw const channel).cast(),
                    size_of_val(&channel),
                    false,
                    channel.cast(),
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Enqueued,
            ));
            hew_mailbox_free(mb);
            assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
            crate::reply_channel::hew_reply_channel_free(channel);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn cooperative_close_after_copy_preserves_source_ownership() {
        let _runtime = crate::runtime_test_guard();
        let _guard = crate::runtime_test_guard();
        for ask in [false, true] {
            MESSAGE_DROP_COUNT.store(0, Ordering::SeqCst);
            // SAFETY: this test keeps the mailbox and channel live through the
            // joined producer and is the only teardown owner.
            unsafe {
                let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
                hew_mailbox_set_message_drop_fn(mb, Some(message_test_drop_glue));
                let channel = crate::reply_channel::hew_reply_channel_new();
                crate::reply_channel::hew_reply_channel_retain(channel);
                let (hook, copied, resume) = BlockPreWaitHookGuard::install(mb);
                let mb_send = crate::send_ptr::SendPtr::new(mb);
                let channel_send = crate::send_ptr::SendPtr::new(channel.cast::<c_void>());
                let producer = std::thread::spawn(move || {
                    let mb_send = mb_send;
                    let channel_send = channel_send;
                    let mb = mb_send.as_ptr();
                    let channel = channel_send.as_ptr();
                    let payload = 42i32;
                    if ask {
                        mailbox_send_with_reply_cooperative(
                            mb,
                            2,
                            (&raw const payload).cast_mut().cast(),
                            size_of_val(&payload),
                            channel,
                            crate::actor_caller::local_sender(),
                        )
                    } else {
                        let slot = crate::read_slot::hew_read_slot_new();
                        let (status, registration) = mailbox_await_send(
                            mb,
                            2,
                            (&raw const payload).cast_mut().cast(),
                            size_of_val(&payload),
                            ptr::null_mut(),
                            slot,
                        );
                        assert_eq!(registration, 0);
                        hew_read_slot_free(slot);
                        status
                    }
                });
                copied.wait();
                mailbox_close(mb);
                resume.wait();
                assert_eq!(producer.join().unwrap(), HewError::ErrActorStopped as i32);
                drop(hook);
                assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 0);
                assert_eq!(crate::reply_channel::ref_count_for_test(channel), 2);
                hew_mailbox_free(mb);
                assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 0);
                crate::reply_channel::hew_reply_channel_free(channel);
                crate::reply_channel::hew_reply_channel_free(channel);
            }
        }
    }

    #[test]
    fn try_send_block_policy_fails_immediately() {
        // Block policy must fail immediately on try_send (non-blocking contract).
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();

            assert_eq!(
                hew_mailbox_try_send(mb, 0, p, size_of::<i32>()),
                HewError::Ok as i32
            );
            // Full with Block policy — must return ErrMailboxFull immediately.
            assert_eq!(
                hew_mailbox_try_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrMailboxFull as i32,
                "try_send with Block must fail immediately, not block"
            );

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn native_terminal_refusal_preserves_envelope_ownership() {
        static DROPPED: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn drop_payload(_: *mut c_void) {
            DROPPED.fetch_add(1, Ordering::Relaxed);
        }
        // SAFETY: the test owns the mailbox and unpublished envelope throughout.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Fail);
            mailbox_close(mb);
            let payload = crate::actor_native::hew_actor_payload_alloc(1);
            let envelope = hew_msg_envelope_new(payload, 1, Some(drop_payload));
            assert!(matches!(
                admit_native_terminal(&*mb, 9, envelope),
                SendOutcome::Closed
            ));
            assert_eq!(DROPPED.load(Ordering::Relaxed), 0);
            hew_msg_envelope_release(envelope);
            assert_eq!(DROPPED.load(Ordering::Relaxed), 1);
            assert!(hew_mailbox_try_recv(mb).is_null());
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn try_send_closed_returns_err_closed() {
        // try_send on a closed mailbox must return ErrClosed (-4), matching the
        // WASM mailbox parity contract (not ErrActorStopped).
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();

            mailbox_close(mb);

            assert_eq!(
                hew_mailbox_try_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrClosed as i32,
                "try_send on closed mailbox must return ErrClosed, not ErrActorStopped"
            );

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn send_closed_returns_err_actor_stopped() {
        // hew_mailbox_send (blocking variant) on a closed native mailbox must
        // return ErrActorStopped (-2), NOT ErrClosed (-4).
        //
        // Intentional native/WASM divergence:
        //   native hew_mailbox_send      → ErrActorStopped (-2)
        //   native hew_mailbox_try_send  → ErrClosed       (-4)
        //   WASM   hew_mailbox_send      → ErrClosed       (-4)
        //
        // The blocking send surfaces the actor-layer error; the non-blocking
        // variant surfaces the raw mailbox state.  WASM has no blocking send so
        // both variants use ErrClosed there.
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();

            mailbox_close(mb);

            assert_eq!(
                hew_mailbox_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrActorStopped as i32,
                "hew_mailbox_send on closed mailbox must return ErrActorStopped, not ErrClosed"
            );

            hew_mailbox_free(mb);
        }
    }

    /// A close published after the blocking copy-send path checks `closed`,
    /// but before it parks, must still wake that sender with
    /// `ErrActorStopped`. The rendezvous forces the exact lost-notification
    /// window; no timing delay or follow-up notification participates.
    #[test]
    fn block_close_in_check_to_park_gap_wakes_copy_sender() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: the mailbox remains live until both spawned threads join.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            let filler: i32 = 1;
            assert_eq!(
                hew_mailbox_send(
                    mb,
                    0,
                    (&raw const filler).cast_mut().cast(),
                    size_of::<i32>(),
                ),
                HewError::Ok as i32
            );

            let (_hook, entered, release) = BlockPreWaitHookGuard::install(mb);
            let mb_send_sender = crate::send_ptr::SendPtr::new(mb);
            let mb_send_closer = crate::send_ptr::SendPtr::new(mb);
            let sender = std::thread::spawn(move || {
                let mb_send_sender = mb_send_sender;
                let value: i32 = 2;
                // SAFETY: main keeps the mailbox live through this join and
                // `value` remains readable for the duration of the call.
                hew_mailbox_send(
                    mb_send_sender.as_ptr(),
                    1,
                    (&raw const value).cast_mut().cast(),
                    size_of::<i32>(),
                )
            });

            // Sender owns slow_path + block_wait and has rechecked closed=false.
            entered.wait();
            let closer = std::thread::spawn(move || {
                let mb_send_closer = mb_send_closer;
                // SAFETY: main keeps the mailbox live through this join.
                mailbox_close(mb_send_closer.as_ptr());
            });

            // Close publishes before it joins block_wait. Once observed here,
            // releasing the sender forces it to park before close can notify.
            let close_deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
            while !(*mb).is_closed() {
                assert!(
                    std::time::Instant::now() < close_deadline,
                    "closer did not publish the closed predicate"
                );
                std::thread::yield_now();
            }
            release.wait();

            closer.join().expect("closer thread panicked");
            assert_eq!(
                sender.join().expect("sender thread panicked"),
                HewError::ErrActorStopped as i32,
                "the one close notification must wake the pre-wait sender"
            );
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn block_one_capacity_wake_then_close_wakes_remaining_sender() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: the mailbox remains live until both senders join.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Block);
            // SAFETY: this fixture exercises two concurrent waiters on one queued slot.
            (*mb).set_waiters(2);
            let filler: i32 = 1;
            assert_eq!(
                hew_mailbox_send(
                    mb,
                    0,
                    (&raw const filler).cast_mut().cast(),
                    size_of::<i32>(),
                ),
                HewError::Ok as i32
            );

            let (_hook, entered, release) = BlockPreWaitHookGuard::install(mb);
            let (done_tx, done_rx) = std::sync::mpsc::channel();
            let mut workers = Vec::new();
            for value in [2_i32, 3_i32] {
                let done_tx = done_tx.clone();
                let mb_send = crate::send_ptr::SendPtr::new(mb);
                workers.push(std::thread::spawn(move || {
                    let mb_send = mb_send;
                    let result = hew_mailbox_send(
                        mb_send.as_ptr(),
                        value,
                        (&raw const value).cast_mut().cast(),
                        size_of::<i32>(),
                    );
                    done_tx.send(result).expect("result receiver remains live");
                }));
            }
            drop(done_tx);

            entered.wait();
            release.wait();
            let first = hew_mailbox_try_recv(mb);
            assert!(!first.is_null());
            hew_msg_node_free(first);

            assert_eq!(
                done_rx
                    .recv_timeout(std::time::Duration::from_secs(5))
                    .expect("one sender must consume the capacity wake"),
                HewError::Ok as i32
            );
            mailbox_close(mb);
            assert_eq!(
                done_rx
                    .recv_timeout(std::time::Duration::from_secs(5))
                    .expect("close must wake the remaining sender"),
                HewError::ErrActorStopped as i32
            );
            for worker in workers {
                worker.join().expect("sender panicked");
            }
            hew_mailbox_free(mb);
        }
    }

    /// The has-messages SPLIT: a queued system message is INVISIBLE to the
    /// user-lane query and visible to the system-aware one. This is the
    /// behavioural half of the classification move — `hew_mailbox_has_messages`
    /// is `internal` precisely because it answers `1` here, which lets a
    /// mailbox holder detect a pending supervisor/`Exit`/`Down` signal in an
    /// otherwise-empty mailbox.
    ///
    /// Counterfactual: implement `hew_mailbox_has_user_messages` by delegating
    /// to `hew_mailbox_has_messages` (the pre-split behaviour) and the first
    /// assertion fails.
    #[test]
    fn user_lane_query_does_not_observe_a_queued_system_message() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let s: i32 = 99;

            hew_mailbox_send_sys(
                mb,
                HewSysMsg::Exit.as_i32(),
                (&raw const s).cast_mut().cast(),
                size_of::<i32>(),
            );

            assert_eq!(
                hew_mailbox_has_user_messages(mb),
                0,
                "the user-lane query must not reveal a queued system message"
            );
            assert_eq!(
                hew_mailbox_has_messages(mb),
                1,
                "the system-aware scheduler query still sees the system lane"
            );

            // A user message is visible to both.
            let u: i32 = 10;
            hew_mailbox_send(mb, 1, (&raw const u).cast_mut().cast(), size_of::<i32>());
            assert_eq!(hew_mailbox_has_user_messages(mb), 1);
            assert_eq!(hew_mailbox_has_messages(mb), 1);

            hew_mailbox_free(mb);
        }
    }

    /// A user message that arrives after the receiver found the system queue
    /// empty may have been sent because of a system message that arrived in
    /// between. It must not overtake that message.
    #[test]
    fn a_user_message_never_overtakes_the_system_message_before_it() {
        fn both_arrive(mb: &HewMailbox) {
            if mb.use_slow_path && mb.slow_path.try_lock().is_err() {
                // The receiver keeps user senders out here.
                return;
            }
            let mb = ptr::from_ref(mb).cast_mut();
            // SAFETY: the receiver keeps the mailbox live.
            unsafe {
                hew_mailbox_send_sys(mb, HewSysMsg::Down as i32, ptr::null_mut(), 0);
                assert_eq!(
                    hew_mailbox_send(mb, 7, ptr::null_mut(), 0),
                    HewError::Ok as i32
                );
            }
        }
        // SAFETY: the test owns both mailboxes and is their only consumer.
        unsafe {
            for mb in [
                hew_mailbox_new(),
                hew_mailbox_new_with_policy(4, HewOverflowPolicy::DropOld),
            ] {
                RECV_PAST_SYS_HOOK.set(Some(both_arrive));
                let first = mailbox_try_recv_with_origin(mb);
                assert!(first.node.is_null(), "the call overtook the notice");
                if !(*mb).use_slow_path {
                    let notice = mailbox_try_recv_with_origin(mb);
                    assert!(matches!(notice.origin, Origin::Sys(HewSysMsg::Down)));
                    hew_msg_node_free(notice.node);
                    let call = mailbox_try_recv_with_origin(mb);
                    assert_eq!((*call.node).msg_type, 7);
                    hew_msg_node_free(call.node);
                }
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn sys_messages_have_priority() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let u: i32 = 10;
            let s: i32 = 99;

            // Send a user message first, then a system message.
            hew_mailbox_send(mb, 1, (&raw const u).cast_mut().cast(), size_of::<i32>());
            hew_mailbox_send_sys(
                mb,
                HewSysMsg::Exit.as_i32(),
                (&raw const s).cast_mut().cast(),
                size_of::<i32>(),
            );

            // Recv should return the system message first.
            let node = hew_mailbox_try_recv(mb);
            assert_eq!((*node).msg_type, HewSysMsg::Exit.as_i32());
            hew_msg_node_free(node);

            let node = hew_mailbox_try_recv(mb);
            assert_eq!((*node).msg_type, 1);
            hew_msg_node_free(node);

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn recv_sys_only() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let val: i32 = 5;
            let p = (&raw const val).cast_mut().cast();

            hew_mailbox_send(mb, 1, p, size_of::<i32>());
            hew_mailbox_send_sys(mb, HewSysMsg::Exit.as_i32(), p, size_of::<i32>());

            // try_recv_sys should only return system messages.
            let node = hew_mailbox_try_recv_sys(mb);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, HewSysMsg::Exit.as_i32());
            hew_msg_node_free(node);

            // No more system messages.
            let node = hew_mailbox_try_recv_sys(mb);
            assert!(node.is_null());

            hew_mailbox_free(mb);
        }
    }

    /// The system count reservation must be visible before a node becomes
    /// reachable. The counterfactual links first, lets the consumer dequeue
    /// from zero, and deterministically observes `usize::MAX`; production
    /// exposes the reservation first and never underflows.
    #[test]
    #[expect(
        clippy::undocumented_unsafe_blocks,
        reason = "the deterministic two-ordering fixture keeps raw mailbox/node operations compact inside its unsafe case helper"
    )]
    fn sys_count_is_published_before_consumer_reachability() {
        unsafe fn run_case(publish_count_first: bool) {
            let mb = unsafe { hew_mailbox_new() };
            assert!(!mb.is_null());
            let node = unsafe {
                msg_node_alloc_sys(
                    HewSysMsg::Exit.as_i32(),
                    ptr::null_mut(),
                    0,
                    ptr::null_mut(),
                )
            };
            assert!(!node.is_null());

            let (hook, entered, release) = SysCountPublicationHookGuard::install(unsafe { &*mb });
            // SAFETY: mailbox and node outlive the joined producer.
            let mb_send = unsafe { crate::send_ptr::SendPtr::new(mb) };
            // SAFETY: node remains live until consumed or freed by this test.
            let node_send = unsafe { crate::send_ptr::SendPtr::new(node) };
            let producer = std::thread::spawn(move || {
                let mb_send = mb_send;
                let node_send = node_send;
                // SAFETY: mailbox and node outlive this joined producer.
                unsafe {
                    enqueue_sys_node_inner(
                        &*mb_send.as_ptr(),
                        node_send.as_ptr(),
                        publish_count_first,
                    );
                };
            });
            entered.wait();

            if publish_count_first {
                assert_eq!(
                    unsafe { (*mb).sys_count.load(Ordering::Acquire) },
                    1,
                    "reservation is visible before queue publication"
                );
                assert!(
                    unsafe { hew_mailbox_try_recv_sys(mb) }.is_null(),
                    "count publication alone does not fabricate a reachable node"
                );
                assert_eq!(
                    unsafe { (*mb).sys_count.load(Ordering::Acquire) },
                    1,
                    "an empty dequeue cannot consume the reservation"
                );
                release.wait();
                producer.join().expect("system producer");
                let received = unsafe { hew_mailbox_try_recv_sys(mb) };
                assert_eq!(received, node);
                assert_eq!(unsafe { (*mb).sys_count.load(Ordering::Acquire) }, 0);
                unsafe { hew_msg_node_free(received) };
            } else {
                assert_eq!(
                    unsafe { (*mb).sys_count.load(Ordering::Acquire) },
                    0,
                    "counterfactual pauses after link but before count"
                );
                let received = unsafe { hew_mailbox_try_recv_sys(mb) };
                assert_eq!(received, node, "consumer wins before omitted publication");
                assert_eq!(
                    unsafe { (*mb).sys_count.load(Ordering::Acquire) },
                    usize::MAX,
                    "dequeue-before-increment wraps the unsigned system count"
                );
                release.wait();
                producer.join().expect("counterfactual producer");
                assert_eq!(
                    unsafe { (*mb).sys_count.load(Ordering::Acquire) },
                    0,
                    "late increment merely wraps the corrupted count back"
                );
                unsafe { hew_msg_node_free(received) };
            }

            drop(hook);
            unsafe { hew_mailbox_free(mb) };
        }

        // Red-first omission, then production.
        unsafe {
            run_case(false);
            run_case(true);
        }
    }

    /// The user count reservation follows the same publication rule as the
    /// system queue: a reachable node must never race ahead of its count.
    /// Linking first lets a consumer deterministically decrement zero to
    /// `-1`; production reserves first and preserves the count.
    #[test]
    #[expect(
        clippy::undocumented_unsafe_blocks,
        reason = "the deterministic two-ordering fixture keeps raw mailbox/node operations compact inside its unsafe case helper"
    )]
    fn user_count_is_published_before_consumer_reachability() {
        unsafe fn run_case(publish_count_first: bool, slow_path: bool) {
            let mb = if slow_path {
                unsafe { hew_mailbox_new_with_policy(1, OverflowPolicy::DropOld) }
            } else {
                unsafe { hew_mailbox_new() }
            };
            assert!(!mb.is_null());
            let node = unsafe {
                msg_node_alloc(
                    17,
                    ptr::null_mut(),
                    0,
                    ptr::null_mut(),
                    crate::actor_caller::local_sender(),
                    None,
                )
            };
            assert!(!node.is_null());

            let (hook, entered, release) = UserCountPublicationHookGuard::install(node);
            // SAFETY: mailbox and node outlive the joined producer.
            let mb_send = unsafe { crate::send_ptr::SendPtr::new(mb) };
            // SAFETY: node remains live until consumed or freed by this test.
            let node_send = unsafe { crate::send_ptr::SendPtr::new(node) };
            let producer = std::thread::spawn(move || {
                let mb_send = mb_send;
                let node_send = node_send;
                // SAFETY: mailbox and node outlive this joined producer.
                unsafe {
                    enqueue_user_node_inner(
                        &*mb_send.as_ptr(),
                        node_send.as_ptr(),
                        publish_count_first,
                    );
                };
            });
            entered.wait();

            if publish_count_first {
                assert_eq!(
                    unsafe { (*mb).count.load(Ordering::Acquire) },
                    1,
                    "reservation is visible before queue publication"
                );
                assert!(
                    unsafe { hew_mailbox_try_recv(mb) }.is_null(),
                    "count publication alone does not fabricate a reachable node"
                );
                assert_eq!(
                    unsafe { (*mb).count.load(Ordering::Acquire) },
                    1,
                    "an empty dequeue cannot consume the reservation"
                );
                release.wait();
                producer.join().expect("user producer");
                let received = unsafe { hew_mailbox_try_recv(mb) };
                assert_eq!(received, node);
                assert_eq!(unsafe { (*mb).count.load(Ordering::Acquire) }, 0);
                drop(hook);
                unsafe { hew_msg_node_free(received) };
            } else {
                assert_eq!(
                    unsafe { (*mb).count.load(Ordering::Acquire) },
                    0,
                    "counterfactual pauses after link but before count"
                );
                let received = unsafe { hew_mailbox_try_recv(mb) };
                assert_eq!(received, node, "consumer wins before omitted publication");
                assert_eq!(
                    unsafe { (*mb).count.load(Ordering::Acquire) },
                    -1,
                    "dequeue-before-increment makes the user count negative"
                );
                release.wait();
                producer.join().expect("counterfactual producer");
                assert_eq!(
                    unsafe { (*mb).count.load(Ordering::Acquire) },
                    0,
                    "late increment merely hides the transiently corrupted count"
                );
                drop(hook);
                unsafe { hew_msg_node_free(received) };
            }

            unsafe { hew_mailbox_free(mb) };
        }

        // Red-first omission, then production, on both queue implementations.
        unsafe {
            for slow_path in [false, true] {
                run_case(false, slow_path);
                run_case(true, slow_path);
            }
        }
    }

    #[test]
    fn recv_empty_returns_null() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            assert!(hew_mailbox_try_recv(mb).is_null());
            assert!(hew_mailbox_try_recv_sys(mb).is_null());
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn null_data_succeeds() {
        // SAFETY: test owns the mailbox exclusively; null data is a valid input.
        unsafe {
            let mb = hew_mailbox_new();
            let rc = hew_mailbox_send(mb, 7, ptr::null_mut(), 0);
            assert_eq!(rc, 0);

            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, 7);
            assert!((*node).data.is_null());
            assert_eq!((*node).data_size, 0);
            hew_msg_node_free(node);

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn send_sys_refuses_unknown_kind_and_records_last_error() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            crate::hew_clear_error();
            let mb = hew_mailbox_new();
            hew_mailbox_send_sys(mb, 99, ptr::null_mut(), 0);
            assert_eq!(hew_mailbox_sys_len(mb), 0);
            assert_eq!(hew_mailbox_has_messages(mb), 0);

            let err_ptr = crate::hew_last_error();
            assert!(
                !err_ptr.is_null(),
                "unknown sys_msg kind must set last_error"
            );
            let err_msg = std::ffi::CStr::from_ptr(err_ptr).to_string_lossy();
            assert!(
                err_msg.contains("unknown kind 99"),
                "unexpected last_error: {err_msg}"
            );
            crate::hew_clear_error();

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn sys_bypasses_capacity() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new_bounded(1);
            let val: i32 = 1;
            let p = (&raw const val).cast_mut().cast();

            // Fill user queue.
            hew_mailbox_send(mb, 0, p, size_of::<i32>());
            // User queue is full.
            assert_eq!(
                hew_mailbox_send(mb, 0, p, size_of::<i32>()),
                HewError::ErrMailboxFull as i32
            );
            // A real lifecycle signal should still succeed. It must be a
            // member of the closed `HewSysMsg` set: this entry point refuses
            // anything else, so an arbitrary integer here would make the
            // assertion pass on the queued USER message alone.
            hew_mailbox_send_sys(mb, HewSysMsg::Exit.as_i32(), p, size_of::<i32>());
            assert_eq!(hew_mailbox_sys_len(mb), 1);
            assert_eq!(hew_mailbox_has_messages(mb), 1);

            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn deep_copy_isolation() {
        // SAFETY: test owns the mailbox exclusively; all pointers are valid.
        unsafe {
            let mb = hew_mailbox_new();
            let mut val: i32 = 100;
            hew_mailbox_send(mb, 0, (&raw mut val).cast(), size_of::<i32>());

            // Mutate original after send.
            val = 999;

            let node = hew_mailbox_try_recv(mb);
            // Message should have the original value.
            assert_eq!(*((*node).data.cast::<i32>()), 100);
            hew_msg_node_free(node);

            // Suppress unused-value warning.
            let _ = val;

            hew_mailbox_free(mb);
        }
    }

    unsafe fn assert_mailbox_free_unblocks_reply_waiter(mb: *mut HewMailbox) {
        use crate::reply_channel::{
            hew_reply_channel_free, hew_reply_channel_is_ready_for_test, hew_reply_channel_new,
            hew_reply_channel_retain, hew_reply_wait_timeout,
        };
        use std::sync::Barrier;
        use std::thread;
        use std::time::Duration;
        // Reply channels are counted process-wide.
        let _guard = crate::runtime_test_guard();

        // SAFETY: all raw pointers are valid; ownership is carefully tracked.
        unsafe {
            // Allocate a reply channel. refs=1 (owned by the waiter side).
            let ch = hew_reply_channel_new();
            assert!(!ch.is_null());

            // Retain a second reference for the message node's "sender" slot.
            // refs=2 after this call.
            hew_reply_channel_retain(ch);

            // Enqueue a message with the reply channel attached without
            // dispatching it, simulating an actor that is freed before it can
            // process the message.
            let rc = hew_mailbox_send_with_reply(mb, 1, ptr::null_mut(), 0, ch.cast());
            assert_eq!(rc, 0, "send_with_reply should succeed");

            // Barrier so the waiter thread is definitely blocking before we
            // free the mailbox.
            let barrier = Arc::new(Barrier::new(2));
            let barrier_clone = barrier.clone();

            // Encode the channel pointer as usize so the closure is Send
            // (usize: Send; *mut T: !Send). The pointer remains valid for the
            // life of the test because we hold the waiter-side reference.
            let ch_addr: usize = ch as usize;

            // Waiter thread: waits with a timeout so a regression fails fast
            // instead of hanging the test process until the job-level timeout.
            let waiter = thread::spawn(move || {
                barrier_clone.wait();
                // SAFETY: ch_addr encodes a valid HewReplyChannel pointer;
                // single-reader guarantee holds since only this thread calls
                // hew_reply_wait_timeout on this channel. Outer unsafe block covers
                // this closure.
                let ch_ptr = ch_addr as *mut crate::reply_channel::HewReplyChannel;
                let val = hew_reply_wait_timeout(ch_ptr, 1_000);
                let observed_reply = hew_reply_channel_is_ready_for_test(ch_ptr);
                // hew_msg_node_free sends an empty reply (null, 0), so val
                // must be null.
                let got_null = val.is_null();
                // Release the waiter's reference (refs: 1→0 → freed).
                hew_reply_channel_free(ch_ptr);
                (got_null, observed_reply)
            });

            // Let the waiter reach hew_reply_wait before we tear down.
            barrier.wait();
            // Small yield so the waiter thread has time to enter the condvar.
            thread::sleep(Duration::from_millis(5));

            // drain_and_free() calls hew_msg_node_free, which calls hew_reply()
            // to unblock the waiter.
            hew_mailbox_free(mb);

            let (got_null, observed_reply) = waiter.join().expect("waiter thread panicked");
            assert!(
                observed_reply,
                "reply waiter timed out instead of observing the mailbox teardown reply"
            );
            assert!(
                got_null,
                "reply waiter must receive a null/empty reply when mailbox is freed with a queued ask node"
            );
        }
    }

    // Regression test: fast-path mailbox teardown must retire queued
    // reply-bearing nodes via hew_msg_node_free so that ask waiters are
    // unblocked promptly rather than blocking until timeout.
    /// Actor teardown is user-declarable (`hew_actor_free` is `stable`) and it
    /// reaches system-lane destruction through `hew_mailbox_free`, which must
    /// count and name every undispatched signal it discards. The counter is
    /// process-wide, so the assertion is a lower bound on the delta.
    #[test]
    fn mailbox_teardown_accounts_for_the_system_signals_it_discards() {
        let before = sys_lane_signals_retired();
        // SAFETY: the test owns the mailbox exclusively for its whole lifetime.
        unsafe {
            let mb = hew_mailbox_new();
            assert!(mailbox_send_sys_checked(
                mb,
                HewSysMsg::Exit,
                ptr::null_mut(),
                0
            ));
            assert_eq!(hew_mailbox_sys_len(mb), 1);
            hew_mailbox_free(mb);
        }
        assert!(
            sys_lane_signals_retired() > before,
            "mailbox teardown must account for the undispatched system signal it discarded"
        );
    }

    #[test]
    fn drain_and_free_unblocks_reply_waiter() {
        // SAFETY: helper fully owns the mailbox pointer for the duration.
        unsafe {
            let mb = hew_mailbox_new();
            assert!(
                !(*mb).use_slow_path,
                "unbounded mailbox should use fast path"
            );
            assert_mailbox_free_unblocks_reply_waiter(mb);
        }
    }

    #[test]
    fn slow_path_mailbox_free_unblocks_reply_waiter() {
        // SAFETY: helper fully owns the mailbox pointer for the duration.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::DropOld);
            assert!((*mb).use_slow_path, "DropOld mailbox should use slow path");
            assert_mailbox_free_unblocks_reply_waiter(mb);
        }
    }

    #[test]
    fn fast_path_queue_tolerates_concurrent_producers_and_immediate_frees() {
        use std::sync::Barrier;
        use std::thread;

        const PRODUCERS: usize = if cfg!(miri) { 2 } else { 8 };
        const PER_PRODUCER: usize = if cfg!(miri) { 16 } else { 4_000 };
        const ROUNDS: usize = if cfg!(miri) { 1 } else { 4 };
        const TOTAL: usize = PRODUCERS * PER_PRODUCER;

        for _round in 0..ROUNDS {
            let q = Arc::new(MpscQueue::new().expect("queue allocation should succeed"));
            let start = Arc::new(Barrier::new(PRODUCERS + 1));
            let mut handles = Vec::new();

            for producer_id in 0..PRODUCERS {
                let q = Arc::clone(&q);
                let start = Arc::clone(&start);
                handles.push(thread::spawn(move || {
                    start.wait();
                    for seq in 0..PER_PRODUCER {
                        let msg_type = i32::try_from(producer_id * PER_PRODUCER + seq)
                            .expect("test payload id fits in i32");
                        // SAFETY: null payload + zero size is a valid message.
                        let node = unsafe {
                            msg_node_alloc(
                                msg_type,
                                ptr::null(),
                                0,
                                ptr::null_mut(),
                                crate::actor_caller::local_sender(),
                                None,
                            )
                        };
                        assert!(!node.is_null(), "message allocation must succeed");
                        // SAFETY: each node is freshly allocated and exclusively
                        // owned by this producer until publish.
                        unsafe { q.enqueue(node) };
                        if seq % 64 == 0 {
                            thread::yield_now();
                        }
                    }
                }));
            }

            start.wait();

            let mut consumed = 0;
            while consumed < TOTAL {
                // SAFETY: single-consumer loop owns dequeue access.
                let node = match unsafe { q.try_dequeue() } {
                    TryDequeueResult::Node(node) => node,
                    TryDequeueResult::Empty | TryDequeueResult::Inconsistent => {
                        thread::yield_now();
                        continue;
                    }
                };
                consumed += 1;
                // SAFETY: the queue handed ownership of `node` to the consumer.
                unsafe { hew_msg_node_free(node) };
                if consumed % 1024 == 0 {
                    thread::yield_now();
                }
            }

            for handle in handles {
                handle.join().expect("producer thread panicked");
            }

            assert_eq!(
                consumed, TOTAL,
                "consumer must observe every published node"
            );

            let q = Arc::try_unwrap(q).expect("queue still shared after producers joined");
            // SAFETY: queue is exclusively owned and should contain only the stub.
            unsafe { q.drain_and_free() };
        }
    }

    /// The MPSC stable stub is disambiguated from a real message by POINTER
    /// IDENTITY, never by its `msg_type`. `MPSC_STUB_MSG_TYPE` is an arbitrary
    /// stamp with no reserved status: the whole `i32` space is live and
    /// user-reachable, so a real message may legitimately carry exactly that
    /// value. This pins the property that actually holds — a message stamped
    /// identically to the stub still round-trips as an ordinary node and is
    /// never mistaken for the stub, and the stub is never handed out.
    #[test]
    fn stub_stamp_value_is_not_reserved_against_real_messages() {
        let q = MpscQueue::new().expect("queue allocation should succeed");
        let stub = q.stub_ptr();
        // SAFETY: the stub stays live for the queue's lifetime and this thread
        // exclusively owns `q`.
        let stamp = unsafe { (*stub).msg_type };

        for _round in 0..3 {
            // A real message carrying the stub's own stamp: legal on the public
            // ABI, and the queue must treat it as any other message.
            // SAFETY: null payload + zero size is a valid message.
            let node = unsafe {
                msg_node_alloc(
                    stamp,
                    ptr::null(),
                    0,
                    ptr::null_mut(),
                    crate::actor_caller::local_sender(),
                    None,
                )
            };
            assert!(!node.is_null(), "message allocation must succeed");
            assert_ne!(node, stub, "a real node is never the stub allocation");
            // SAFETY: freshly allocated and exclusively owned until publish.
            unsafe { q.enqueue(node) };

            // SAFETY: this thread is the sole consumer.
            let received = unsafe { q.try_dequeue() };
            assert_eq!(
                received,
                TryDequeueResult::Node(node),
                "a message stamped like the stub must still be delivered"
            );
            assert_ne!(
                received,
                TryDequeueResult::Node(stub),
                "disambiguation is by pointer identity, so the stub is not returned"
            );
            // SAFETY: the queue handed ownership of `node` to the consumer.
            unsafe { hew_msg_node_free(node) };

            // SAFETY: this thread is the sole consumer.
            let drained = unsafe { q.try_dequeue() };
            assert_eq!(
                drained,
                TryDequeueResult::Empty,
                "queue must read empty once the message is consumed"
            );
        }

        // SAFETY: the queue is exclusively owned and holds only the stub.
        unsafe { q.drain_and_free() };
    }

    /// Release-visible counterpart of the `debug_assert!` in
    /// [`MpscQueue::consumer_success`]: the stable stub is re-injected by the
    /// consumer on every drain-to-empty, so every dequeue path must step over
    /// it. Handing it out would let the caller free a node the producers still
    /// hold a live pointer to.
    #[test]
    fn stable_stub_never_escapes_to_the_consumer() {
        // burst 1 exercises the single-real-node re-injection path; larger
        // bursts exercise the linked-successor path. Repeated rounds start the
        // second and third burst from a tail that IS the re-injected stub.
        for burst in [1usize, 2, 5] {
            let q = MpscQueue::new().expect("queue allocation should succeed");
            let stub = q.stub_ptr();
            for _round in 0..3 {
                for seq in 0..burst {
                    let msg_type = i32::try_from(seq).expect("test payload id fits in i32");
                    // SAFETY: null payload + zero size is a valid message.
                    let node = unsafe {
                        msg_node_alloc(
                            msg_type,
                            ptr::null(),
                            0,
                            ptr::null_mut(),
                            crate::actor_caller::local_sender(),
                            None,
                        )
                    };
                    assert!(!node.is_null(), "message allocation must succeed");
                    // SAFETY: freshly allocated and exclusively owned until publish.
                    unsafe { q.enqueue(node) };
                }
                for _ in 0..burst {
                    // SAFETY: this thread is the sole consumer.
                    let TryDequeueResult::Node(node) = (unsafe { q.try_dequeue() }) else {
                        panic!("published node must be observable");
                    };
                    assert_ne!(
                        node, stub,
                        "the stable stub must never be handed to a consumer"
                    );
                    // SAFETY: the queue handed ownership of `node` to the consumer.
                    unsafe { hew_msg_node_free(node) };
                }
                // SAFETY: this thread is the sole consumer.
                let drained = unsafe { q.try_dequeue() };
                assert_eq!(
                    drained,
                    TryDequeueResult::Empty,
                    "queue must read empty once the burst is consumed"
                );
            }
            // SAFETY: the queue is exclusively owned and holds only the stub.
            unsafe { q.drain_and_free() };
        }
    }

    #[test]
    fn trace_context_preserved_in_dequeue() {
        // Test that trace_context is properly copied during dequeue
        // SAFETY: test owns the mailbox exclusively.
        unsafe {
            let mb = hew_mailbox_new();
            let val: i32 = 42;

            let custom_trace = HewTraceContext {
                trace_id_hi: 0xDEAD_BEEF_1234_5678,
                trace_id_lo: 0x9ABC_DEF0_1234_5678,
                span_id: 0x1122_3344_5566_7788,
                parent_span_id: 0xAABB_CCDD_EEFF_0011,
                flags: 0x01, // sampled
            };

            let _ctx = TestExecutionContext::install(HewExecutionContext::default());
            crate::tracing::set_context(custom_trace);

            let rc = hew_mailbox_send(mb, 1, (&raw const val).cast_mut().cast(), size_of::<i32>());
            assert_eq!(rc, 0);

            // Receive the message
            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());

            assert_eq!((*node).trace_context.trace_id_hi, 0xDEAD_BEEF_1234_5678);
            assert_eq!((*node).trace_context.trace_id_lo, 0x9ABC_DEF0_1234_5678);
            assert_eq!((*node).trace_context.span_id, 0x1122_3344_5566_7788);
            assert_eq!((*node).trace_context.parent_span_id, 0xAABB_CCDD_EEFF_0011);
            assert_eq!((*node).trace_context.flags, 0x01);

            hew_msg_node_free(node);
            hew_mailbox_free(mb);
        }
    }

    // ── Owned envelope tests ──────────────────────────────────────

    /// Drop-glue probe used by envelope tests; bumps a counter so the
    /// test can assert that the final release fires `drop_glue` exactly
    /// once. The counter is process-wide, so each test that touches it holds
    /// `runtime_test_guard`, which also serializes the runtime state the
    /// submissions reach.
    static ENVELOPE_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);
    static MESSAGE_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn envelope_test_drop_glue(_payload: *mut c_void) {
        ENVELOPE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    unsafe extern "C" fn message_test_drop_glue(
        _msg_type: i32,
        _payload: *mut c_void,
        _payload_size: usize,
    ) {
        MESSAGE_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    fn alloc_test_payload(bytes: &[u8]) -> *mut c_void {
        // SAFETY: malloc + memcpy under the standard contract.
        unsafe {
            let buf = crate::mem::buf_try_alloc(bytes.len());
            assert!(!buf.is_null());
            libc::memcpy(buf, bytes.as_ptr().cast(), bytes.len());
            buf
        }
    }

    /// A refusing declaration - `fail`, `block` - hands the message back intact
    /// so its sender may park, retry or readdress it. The sender keeps the
    /// envelope, so nothing is released until it says so.
    #[test]
    fn a_refusing_declaration_preserves_the_rejected_message() {
        let _guard = crate::runtime_test_guard();
        for policy in [HewOverflowPolicy::Fail, HewOverflowPolicy::Block] {
            ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
            // SAFETY: this test owns both mailboxes and the unpublished envelope.
            unsafe {
                let full = hew_mailbox_new_with_policy(1, policy);
                let backup = hew_mailbox_new();
                assert!(!full.is_null() && !backup.is_null());
                let filler = 1_i32;
                assert_eq!(
                    hew_mailbox_send(
                        full,
                        0,
                        (&raw const filler).cast_mut().cast(),
                        size_of::<i32>()
                    ),
                    0
                );
                let payload = alloc_test_payload(b"retained");
                let envelope = hew_msg_envelope_new(payload, 8, Some(envelope_test_drop_glue));
                let outcome = try_admit_native_request(
                    &*full,
                    7,
                    envelope,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                );
                assert!(matches!(
                    (policy, outcome),
                    (HewOverflowPolicy::Fail, SendOutcome::Failed)
                        | (HewOverflowPolicy::Block, SendOutcome::WouldWait)
                ));
                assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 0);
                assert_eq!((*envelope).payload, payload);
                assert!(matches!(
                    try_admit_native_request(
                        &*backup,
                        7,
                        envelope,
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
                hew_mailbox_free(full);
                assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 0);
                hew_mailbox_free(backup);
                assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 1);
            }
        }
    }

    /// A discarding declaration - `drop_new`, `drop_old` - answers the full
    /// queue itself and owns the message it chose to lose. `drop_new` releases
    /// the arriving one; `drop_old` admits it and releases the queued one it
    /// evicted. Neither hands anything back, so neither is retryable.
    #[test]
    fn a_discarding_declaration_answers_a_full_queue_itself() {
        let _guard = crate::runtime_test_guard();
        for policy in [HewOverflowPolicy::DropNew, HewOverflowPolicy::DropOld] {
            ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
            // SAFETY: this test owns the mailbox and both unpublished envelopes.
            unsafe {
                let full = hew_mailbox_new_with_policy(1, policy);
                assert!(!full.is_null());
                let queued = hew_msg_envelope_new(
                    alloc_test_payload(b"queued"),
                    6,
                    Some(envelope_test_drop_glue),
                );
                assert!(matches!(
                    try_admit_native_request(
                        &*full,
                        7,
                        queued,
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
                let arriving = hew_msg_envelope_new(
                    alloc_test_payload(b"arriving"),
                    8,
                    Some(envelope_test_drop_glue),
                );
                let outcome = try_admit_native_request(
                    &*full,
                    7,
                    arriving,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                );
                let decided = match policy {
                    // `drop_new` loses the arriving message.
                    HewOverflowPolicy::DropNew => matches!(outcome, SendOutcome::Dropped),
                    // `drop_old` admits it over the one it evicted.
                    _ => matches!(outcome, SendOutcome::Enqueued),
                };
                assert!(decided, "{policy:?} decides a full queue");
                assert_eq!(
                    ENVELOPE_DROP_COUNT.load(Ordering::SeqCst),
                    1,
                    "{policy:?} releases the message it discarded, exactly once"
                );
                assert_eq!(hew_mailbox_len(full), 1, "{policy:?} respects its bound");
                hew_mailbox_free(full);
                assert_eq!(
                    ENVELOPE_DROP_COUNT.load(Ordering::SeqCst),
                    2,
                    "{policy:?} leaves exactly one message queued"
                );
            }
        }
    }

    #[test]
    fn raw_obligated_request_never_displaces_a_submission() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: the fixture owns the mailbox and retains its unadmitted channel.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::DropOld);
            assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
            let channel = crate::reply_channel::hew_reply_channel_new();
            assert_eq!(
                hew_mailbox_send_with_reply(mb, 2, ptr::null_mut(), 0, channel.cast()),
                HewError::ErrMailboxFull as i32
            );
            crate::reply_channel::hew_reply_channel_free(channel);
            let queued = hew_mailbox_try_recv(mb);
            assert!(!queued.is_null());
            assert_eq!((*queued).msg_type, 1);
            hew_msg_node_free(queued);
            hew_mailbox_free(mb);
        }
    }

    /// `drop_old` never evicts a queued completion call: its caller is waiting
    /// for a reply no handler would then send. With nothing else to discard the
    /// submission immediately returns the request with a full-queue refusal.
    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "keeps both drop-old obligation boundaries and their owned cleanup in one scenario"
    )]
    fn drop_old_evicts_a_queued_submission_and_never_a_queued_ask() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: this test owns the mailbox, the reply channel and each envelope.
        unsafe {
            let mb = hew_mailbox_new_with_policy(2, HewOverflowPolicy::DropOld);
            let channel = crate::reply_channel::hew_reply_channel_new();
            assert!(!mb.is_null() && !channel.is_null());
            let ask =
                hew_msg_envelope_new(alloc_test_payload(b"ask"), 3, Some(envelope_test_drop_glue));
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    7,
                    ask,
                    channel.cast(),
                    true,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Enqueued
            ));
            let one_way = hew_msg_envelope_new(
                alloc_test_payload(b"one-way"),
                7,
                Some(envelope_test_drop_glue),
            );
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    7,
                    one_way,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Enqueued
            ));

            // The queue is full and its oldest message is the ask, so eviction
            // takes the one-way message behind it.
            let newest = hew_msg_envelope_new(
                alloc_test_payload(b"newest"),
                7,
                Some(envelope_test_drop_glue),
            );
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    7,
                    newest,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Enqueued
            ));
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 1);
            let head = hew_mailbox_try_recv(mb);
            assert!(!head.is_null());
            assert!(
                !(*head).reply_channel.is_null(),
                "the queued ask must survive a drop_old admission"
            );
            hew_msg_node_free(head);

            hew_mailbox_free(mb);

            // With every queued message an ask there is nothing this policy may
            // discard, so the submission is refused immediately.
            let asks_only = hew_mailbox_new_with_policy(2, HewOverflowPolicy::DropOld);
            assert!(!asks_only.is_null());
            for slot in 0..2 {
                let channel = crate::reply_channel::hew_reply_channel_new();
                let ask = hew_msg_envelope_new(
                    alloc_test_payload(b"ask"),
                    3,
                    Some(envelope_test_drop_glue),
                );
                assert!(matches!(
                    try_admit_native_request(
                        &*asks_only,
                        slot,
                        ask,
                        channel.cast(),
                        true,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
            }
            let refused = hew_msg_envelope_new(
                alloc_test_payload(b"refused"),
                7,
                Some(envelope_test_drop_glue),
            );
            assert!(
                matches!(
                    try_admit_native_request(
                        &*asks_only,
                        7,
                        refused,
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Failed
                ),
                "with only asks to evict, drop_old refuses instead"
            );
            hew_msg_envelope_release(refused);
            hew_mailbox_free(asks_only);
        }
    }

    #[test]
    fn native_admission_preserves_message_on_close_and_allocates_nothing() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: the mailbox and envelope are private to this test.
        unsafe {
            let mailbox = hew_mailbox_new();
            let payload = alloc_test_payload(b"retained");
            let envelope = hew_msg_envelope_new(payload, 8, Some(envelope_test_drop_glue));
            mailbox_close(mailbox);
            assert!(matches!(
                try_admit_native_request(
                    &*mailbox,
                    7,
                    envelope,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Closed
            ));
            assert_eq!((*envelope).payload, payload);
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 0);
            // The envelope's own node carries the message, so admission
            // allocates nothing even when `mailbox_malloc` is armed to fail.
            let live_mailbox = hew_mailbox_new();
            {
                let _fail = fail_mailbox_alloc_on_nth(0);
                assert!(matches!(
                    try_admit_native_request(
                        &*live_mailbox,
                        7,
                        envelope,
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
                assert!(mailbox_alloc_failure_still_armed());
            }
            hew_mailbox_free(mailbox);
            hew_mailbox_free(live_mailbox);
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 1);
        }
    }

    #[test]
    fn envelope_payload_ptr_is_borrow_only() {
        // SAFETY: standard envelope contract.
        unsafe {
            let payload = alloc_test_payload(b"borrow");
            let env = hew_msg_envelope_new(payload, 6, None);
            let p = hew_msg_envelope_payload_ptr(env);
            assert_eq!(p, payload, "payload_ptr returns the original allocation");
            // Read-through borrow.
            let slice = std::slice::from_raw_parts(p.cast::<u8>(), 6);
            assert_eq!(slice, b"borrow");
            hew_msg_envelope_release(env);
        }
    }

    /// A token that names no live actor has no destination to submit to, so
    /// the submission reports a closed destination and hands the message back
    /// intact. Its sender keeps the envelope and decides what happens next.
    #[test]
    fn an_unresolvable_destination_refuses_and_preserves_the_message() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: standard envelope-new contract; the submission never
        // publishes the envelope, so this test stays its only owner.
        unsafe {
            let payload = alloc_test_payload(b"no-route");
            let env = hew_msg_envelope_new(payload, 8, Some(envelope_test_drop_glue));
            assert!(!env.is_null());
            assert!(matches!(
                crate::actor::try_submit_native_envelope(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    0,
                    env,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Closed
            ));
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 0);
            assert_eq!((*env).payload, payload);
            hew_msg_envelope_release(env);
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 1);
        }
    }

    /// Pins the envelope-release invariant every refusing exit relies on:
    /// releasing a freshly-`new`'d envelope drops it, frees the buffer
    /// container, and fires `drop_glue` exactly once.
    #[test]
    fn envelope_release_after_new_drops_payload_exactly_once() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: standard envelope-new contract; this test owns the envelope.
        unsafe {
            let payload = alloc_test_payload(b"release-once");
            let env = hew_msg_envelope_new(payload, 12, Some(envelope_test_drop_glue));
            assert!(!env.is_null());
            hew_msg_envelope_release(env);
            assert_eq!(
                ENVELOPE_DROP_COUNT.load(Ordering::SeqCst),
                1,
                "release must fire drop_glue exactly once"
            );
        }
    }

    #[test]
    fn envelope_node_free_releases_envelope_branch() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: build a node on the envelope path and free it through
        // the same `hew_msg_node_free` entry point used by the runtime.
        unsafe {
            let payload = alloc_test_payload(b"node-envelope");
            let env = hew_msg_envelope_new(payload, 13, Some(envelope_test_drop_glue));
            let node = msg_node_init_owned(7, env, ptr::null_mut());
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, 7);
            assert_eq!((*node).data, payload, "the C ABI view borrows the payload");
            assert_eq!((*node).envelope, env);

            hew_msg_node_free(node);
            // node free released the envelope; drop glue fired once.
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 1);
        }
    }

    /// An admitted submission delivers its payload by reference: the queued
    /// node aliases the sender's envelope rather than copying its buffer, and
    /// the node free is the envelope's one release.
    #[test]
    fn envelope_admission_delivers_by_reference_and_releases_once() {
        let _guard = crate::runtime_test_guard();
        ENVELOPE_DROP_COUNT.store(0, Ordering::SeqCst);
        // SAFETY: test owns the mailbox exclusively; standard envelope
        // contract; the envelope transfers into the send.
        unsafe {
            let mb = hew_mailbox_new();
            let payload = alloc_test_payload(b"aliased-delivery");
            let env = hew_msg_envelope_new(payload, 16, Some(envelope_test_drop_glue));

            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    9,
                    env,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Enqueued
            ));
            assert_eq!(hew_mailbox_has_messages(mb), 1);
            // Still no release — the queued node owns the envelope.
            assert_eq!(ENVELOPE_DROP_COUNT.load(Ordering::SeqCst), 0);

            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, 9);
            assert_eq!(
                (*node).data,
                payload,
                "the C ABI view carries no copy buffer"
            );
            assert_eq!((*node).envelope, env, "node aliases the original envelope");
            // Receiver borrows the original payload by reference.
            let borrowed = hew_msg_envelope_payload_ptr((*node).envelope);
            assert_eq!(
                borrowed, payload,
                "payload delivered by reference, not copied"
            );
            let slice = std::slice::from_raw_parts(borrowed.cast::<u8>(), 16);
            assert_eq!(slice, b"aliased-delivery");

            // Dispatch/drain consumes the node → single envelope release.
            hew_msg_node_free(node);
            assert_eq!(
                ENVELOPE_DROP_COUNT.load(Ordering::SeqCst),
                1,
                "delivered alias send must release the envelope exactly once"
            );

            hew_mailbox_free(mb);
        }
    }

    /// An actor handle inside a payload struct is reachable through the payload's
    /// drop glue, which the envelope runs exactly once on its release.
    /// We model that with a plain
    /// `Arc<()>` here: dropping the envelope must release exactly one
    /// strong reference, never zero (leak) and never two (double-free).
    #[test]
    fn envelope_drop_glue_decrements_arc_exactly_once() {
        use std::sync::Arc;

        /// Drop glue for a payload buffer that holds an in-place
        /// `Arc<()>`. The envelope free's the buffer afterwards via
        /// `buf_free`; this glue only runs the destructor.
        unsafe extern "C" fn arc_in_buf_drop_glue(payload: *mut c_void) {
            // SAFETY: caller (envelope release) guarantees the buffer
            // holds an initialized `Arc<()>` constructed in-place via
            // `ptr::write` below.
            unsafe { std::ptr::drop_in_place(payload.cast::<Arc<()>>()) };
        }

        let observed: Arc<()> = Arc::new(());
        assert_eq!(Arc::strong_count(&observed), 1);

        // SAFETY: we allocate a buffer the size of one `Arc<()>`,
        // ptr::write a clone into it, and hand ownership to the
        // envelope. The envelope releases the clone via drop_glue and
        // free's the buffer afterwards.
        unsafe {
            let arc_size = std::mem::size_of::<Arc<()>>();
            let buf = crate::mem::buf_try_alloc(arc_size).cast::<Arc<()>>();
            assert!(!buf.is_null());
            std::ptr::write(buf, Arc::clone(&observed));
            // The clone is now owned by `buf`; observed strong = 2.
            assert_eq!(Arc::strong_count(&observed), 2);

            let env = hew_msg_envelope_new(buf.cast(), arc_size, Some(arc_in_buf_drop_glue));
            assert!(!env.is_null());
            // Envelope construction does not touch strong count.
            assert_eq!(Arc::strong_count(&observed), 2);

            // Final release: drop_glue runs (strong → 1), then the
            // envelope free's the buffer + envelope itself.
            hew_msg_envelope_release(env);
            assert_eq!(Arc::strong_count(&observed), 1);
        }
    }

    unsafe extern "C" fn unkeyed_message(
        _msg: i32,
        _left: *const c_void,
        _right: *const c_void,
    ) -> i32 {
        0
    }

    static COALESCE_TEST_DROPS: std::sync::atomic::AtomicUsize =
        std::sync::atomic::AtomicUsize::new(0);

    unsafe extern "C" fn count_envelope_drop(_payload: *mut c_void) {
        COALESCE_TEST_DROPS.fetch_add(1, Ordering::SeqCst);
    }

    unsafe extern "C" fn first_u64_same_key(
        _msg: i32,
        left: *const c_void,
        right: *const c_void,
    ) -> i32 {
        // SAFETY: both live fixture envelopes carry one u64 key.
        i32::from(unsafe { *left.cast::<u64>() == *right.cast::<u64>() })
    }

    unsafe fn keyed_envelope(key: u64) -> *mut HewMsgEnvelope {
        // SAFETY: the envelope takes ownership of this allocation.
        unsafe {
            let payload = mailbox_malloc(size_of::<u64>()).cast::<u64>();
            payload.write(key);
            hew_msg_envelope_new(payload.cast(), size_of::<u64>(), Some(count_envelope_drop))
        }
    }

    #[test]
    fn waiter_promotion_preserves_fifo_across_resize_and_rollback() {
        // SAFETY: this fixture holds the mailbox and both registrations until
        // the unpublished reservations have been rolled back.
        unsafe {
            for policy in [HewOverflowPolicy::Block, HewOverflowPolicy::Fail] {
                let mb = hew_mailbox_new_with_policy(1, policy);
                let mailbox = &*mb;
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);
                let registration = || {
                    let (ready, waker) = crate::wake::blocking::Readiness::new();
                    let mut entry = CapacityRegistration::new(Arc::new(waker));
                    entry.subscribe(mailbox);
                    (ready, entry)
                };
                let (a_ready, mut a) = registration();
                let (ready, mut b) = registration();
                let (_, mut c) = registration();
                let attempt =
                    |entry: &mut CapacityRegistration| mailbox.reserve_or_park(Some(entry));
                assert!(matches!(attempt(&mut a), Err(SendOutcome::WouldWait)));
                assert!(matches!(attempt(&mut b), Err(SendOutcome::Failed)));
                mailbox.set_waiters(2);
                assert!(matches!(attempt(&mut b), Err(SendOutcome::WouldWait)));
                mailbox.set_waiters(0);
                assert!(matches!(attempt(&mut c), Err(SendOutcome::Failed)));
                assert_eq!(mailbox.control(3, 3, 0), 0);
                assert!(a_ready.take_ready(), "resize must wake the FIFO head");
                assert!(
                    !ready.take_ready(),
                    "resize must not broadcast-wake a non-head FIFO waiter"
                );
                assert!(matches!(attempt(&mut b), Err(SendOutcome::WouldWait)));
                let env = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let reservation = reserve_registered_request(
                    mailbox,
                    2,
                    env,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    Some(&mut a),
                )
                .unwrap();
                assert_eq!(hew_mailbox_len(mb), 2);
                assert!(matches!(attempt(&mut b), Err(SendOutcome::WouldWait)));
                drop(reservation);
                assert!(ready.take_ready());
                let replacement = reserve_registered_request(
                    mailbox,
                    3,
                    env,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    Some(&mut b),
                )
                .unwrap();
                drop(replacement);
                hew_msg_envelope_release(env);
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                assert_eq!(hew_mailbox_len(mb), 0);
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn fifo_dequeue_wakes_only_head_waiter_and_preserves_order() {
        // SAFETY: the fixture owns each mailbox, envelope and registration for
        // the duration of this test; this thread is the sole consumer.
        unsafe {
            for policy in [HewOverflowPolicy::Block, HewOverflowPolicy::Fail] {
                let mb = hew_mailbox_new_with_policy(1, policy);
                let mailbox = &*mb;
                mailbox.set_waiters(4);
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);

                let make_waiter = || {
                    let (ready, waker) = crate::wake::blocking::Readiness::new();
                    let mut entry = CapacityRegistration::new(Arc::new(waker));
                    entry.subscribe(mailbox);
                    (ready, entry)
                };
                let (r0, mut w0) = make_waiter();
                let (r1, mut w1) = make_waiter();
                let (r2, mut w2) = make_waiter();

                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w0)),
                    Err(SendOutcome::WouldWait)
                ));
                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w1)),
                    Err(SendOutcome::WouldWait)
                ));
                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w2)),
                    Err(SendOutcome::WouldWait)
                ));

                // Freeing one slot wakes only the FIFO head (`w0`), not `w1` or `w2`.
                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                hew_msg_node_free(node);
                assert!(r0.take_ready(), "head waiter must wake on dequeue");
                assert!(
                    !r1.take_ready(),
                    "second waiter must stay asleep when one slot opens"
                );
                assert!(
                    !r2.take_ready(),
                    "third waiter must stay asleep when one slot opens"
                );

                // Non-head retries still park without stealing the head's turn.
                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w1)),
                    Err(SendOutcome::WouldWait)
                ));

                // `w0` publishes into the freed slot; `w1` and `w2` remain asleep.
                let env0 = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let res0 = reserve_registered_request(
                    mailbox,
                    2,
                    env0,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    Some(&mut w0),
                )
                .expect("head waiter must reserve the freed slot");
                assert!(matches!(res0.publish(), SendOutcome::Enqueued));
                assert!(
                    !r1.take_ready(),
                    "w1 must not wake while queue is full again"
                );
                assert!(
                    !r2.take_ready(),
                    "w2 must not wake while queue is full again"
                );

                // Freeing the next slot wakes `w1` only, leaving `w2` asleep.
                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                assert_eq!((*node).msg_type, 2);
                hew_msg_node_free(node);
                assert!(r1.take_ready(), "new FIFO head w1 must wake on dequeue");
                assert!(!r2.take_ready(), "trailing waiter w2 must remain asleep");

                let env1 = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let res1 = reserve_registered_request(
                    mailbox,
                    3,
                    env1,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    Some(&mut w1),
                )
                .expect("w1 must reserve once promoted to head");
                assert!(matches!(res1.publish(), SendOutcome::Enqueued));

                let node = hew_mailbox_try_recv(mb);
                assert!(!node.is_null());
                assert_eq!((*node).msg_type, 3);
                hew_msg_node_free(node);
                assert!(r2.take_ready(), "w2 must wake once it becomes FIFO head");

                drop(w2);
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn fifo_head_cancellation_hands_turn_to_next_waiter_while_tail_cancel_stays_quiet() {
        // SAFETY: the fixture owns each mailbox and registration for the test.
        unsafe {
            for policy in [HewOverflowPolicy::Block, HewOverflowPolicy::Fail] {
                let mb = hew_mailbox_new_with_policy(1, policy);
                let mailbox = &*mb;
                mailbox.set_waiters(4);
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);

                let make_waiter = || {
                    let (ready, waker) = crate::wake::blocking::Readiness::new();
                    let mut entry = CapacityRegistration::new(Arc::new(waker));
                    entry.subscribe(mailbox);
                    (ready, entry)
                };
                let (r0, mut w0) = make_waiter();
                let (r1, mut w1) = make_waiter();
                let (r2, mut w2) = make_waiter();

                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w0)),
                    Err(SendOutcome::WouldWait)
                ));
                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w1)),
                    Err(SendOutcome::WouldWait)
                ));
                assert!(matches!(
                    mailbox.reserve_or_park(Some(&mut w2)),
                    Err(SendOutcome::WouldWait)
                ));

                // Free one slot: only `w0` wakes.
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                assert!(r0.take_ready());
                assert!(!r1.take_ready());
                assert!(!r2.take_ready());

                // Cancelling a non-head waiter (`w1`) must not wake `w2`.
                w1.release();
                assert!(
                    !r2.take_ready(),
                    "non-head cancel must not wake trailing waiters"
                );

                // Cancelling/timing out the head (`w0`) passes the vacancy to `w2`.
                w0.release();
                assert!(
                    r2.take_ready(),
                    "head cancellation must wake the next surviving FIFO waiter"
                );
                let env = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let res = reserve_registered_request(
                    mailbox,
                    9,
                    env,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    Some(&mut w2),
                )
                .expect("w2 must claim the vacancy after head cancellation");
                assert!(matches!(res.publish(), SendOutcome::Enqueued));
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn fifo_close_and_shutdown_wake_all_parked_native_waiters() {
        // SAFETY: the fixture owns each mailbox and registration for the test.
        unsafe {
            for policy in [HewOverflowPolicy::Block, HewOverflowPolicy::Fail] {
                let mb = hew_mailbox_new_with_policy(1, policy);
                let mailbox = &*mb;
                mailbox.set_waiters(4);
                assert_eq!(hew_mailbox_send(mb, 1, ptr::null_mut(), 0), 0);

                let make_waiter = || {
                    let (ready, waker) = crate::wake::blocking::Readiness::new();
                    let mut entry = CapacityRegistration::new(Arc::new(waker));
                    entry.subscribe(mailbox);
                    (ready, entry)
                };
                let (r0, mut w0) = make_waiter();
                let (r1, mut w1) = make_waiter();
                let (r2, mut w2) = make_waiter();

                for entry in [&mut w0, &mut w1, &mut w2] {
                    assert!(matches!(
                        mailbox.reserve_or_park(Some(entry)),
                        Err(SendOutcome::WouldWait)
                    ));
                }

                // Shutdown/drain wakeup must wake every parked waiter.
                mailbox.wake_all_capacity_waiters();
                assert!(r0.take_ready(), "shutdown wake must reach waiter 0");
                assert!(r1.take_ready(), "shutdown wake must reach waiter 1");
                assert!(r2.take_ready(), "shutdown wake must reach waiter 2");

                // Close must also wake every parked waiter.
                mailbox_close(mb);
                assert!(r0.take_ready(), "close must wake waiter 0");
                assert!(r1.take_ready(), "close must wake waiter 1");
                assert!(r2.take_ready(), "close must wake waiter 2");

                drop((w0, w1, w2));
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn native_reservation_pins_capacity_without_publishing_a_payload() {
        // SAFETY: the fixture owns both queues and each unpublished envelope.
        unsafe {
            for policy in [HewOverflowPolicy::Fail, HewOverflowPolicy::Block] {
                let mailbox = hew_mailbox_new_with_policy(1, policy);
                let envelope = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let reservation = reserve_registered_request(
                    &*mailbox,
                    1,
                    envelope,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    None,
                )
                .unwrap();
                assert_eq!(hew_mailbox_len(mailbox), 1);
                assert!(hew_mailbox_try_recv(mailbox).is_null());
                assert_eq!(
                    hew_mailbox_try_send(mailbox, 2, ptr::null_mut(), 0),
                    HewError::ErrMailboxFull as i32
                );
                drop(reservation);
                assert_eq!(hew_mailbox_len(mailbox), 0);
                hew_msg_envelope_release(envelope);
                hew_mailbox_free(mailbox);
            }
        }
    }

    #[test]
    fn native_reservation_aborts_without_losing_or_replacing_its_victim() {
        // SAFETY: reservation and each receive own their envelopes exclusively.
        unsafe {
            for policy in [HewOverflowPolicy::DropOld, HewOverflowPolicy::Coalesce] {
                let mailbox = hew_mailbox_new_with_policy(1, policy);
                hew_mailbox_set_coalesce_config(
                    mailbox,
                    Some(first_u64_same_key),
                    HewOverflowPolicy::Fail,
                );
                let queued = keyed_envelope(7);
                assert!(matches!(
                    try_admit_native_request(
                        &*mailbox,
                        1,
                        queued,
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
                let arriving = keyed_envelope(7);
                let reservation = reserve_registered_request(
                    &*mailbox,
                    1,
                    arriving,
                    ptr::null_mut(),
                    false,
                    false,
                    crate::actor_caller::local_sender(),
                    None,
                )
                .unwrap();
                assert!(
                    hew_mailbox_try_recv(mailbox).is_null(),
                    "reserved victim remains pinned"
                );
                let concurrent = keyed_envelope(7);
                assert!(matches!(
                    reserve_registered_request(
                        &*mailbox,
                        1,
                        concurrent,
                        ptr::null_mut(),
                        false,
                        false,
                        crate::actor_caller::local_sender(),
                        None,
                    ),
                    Err(SendOutcome::TransferPending)
                ));
                hew_msg_envelope_release(concurrent);
                drop(reservation);
                let original = hew_mailbox_try_recv(mailbox);
                assert_eq!((*original).envelope, queued);
                hew_msg_node_free(original);
                hew_msg_envelope_release(arriving);
                hew_mailbox_free(mailbox);
            }
        }
    }

    /// A parked caller's promoted slot is counted before it is queued. A
    /// one-way sender that meets it cannot decide its policy yet, and must
    /// hear the publication: the receiver may never dequeue again.
    #[test]
    fn promoted_publication_wakes_the_one_way_sender_that_met_its_slot() {
        // SAFETY: the fixture pins the mailbox and both registrations until
        // every reservation is published or rolled back.
        unsafe {
            for policy in [HewOverflowPolicy::DropOld, HewOverflowPolicy::Coalesce] {
                let mb = hew_mailbox_new_with_policy(1, policy);
                let mailbox = &*mb;
                mailbox.set_waiters(1);
                hew_mailbox_set_coalesce_config(
                    mb,
                    Some(first_u64_same_key),
                    HewOverflowPolicy::DropOld,
                );
                assert!(matches!(
                    try_admit_native_request(
                        mailbox,
                        1,
                        keyed_envelope(7),
                        ptr::null_mut(),
                        false,
                        crate::actor_caller::local_sender()
                    ),
                    SendOutcome::Enqueued
                ));
                let (caller_woken, waker) = crate::wake::blocking::Readiness::new();
                let mut asker = CapacityRegistration::new(Arc::new(waker));
                asker.subscribe(mailbox);
                let request = keyed_envelope(8);
                let ask = |entry: &mut CapacityRegistration| {
                    reserve_registered_request(
                        mailbox,
                        1,
                        request,
                        ptr::null_mut(),
                        true,
                        false,
                        crate::actor_caller::local_sender(),
                        Some(entry),
                    )
                };
                assert!(matches!(ask(&mut asker), Err(SendOutcome::WouldWait)));
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                assert!(
                    caller_woken.take_ready(),
                    "the dequeue wakes the parked caller"
                );
                let promoted = ask(&mut asker).unwrap();

                let (told, waker) = crate::wake::blocking::Readiness::new();
                let mut teller = CapacityRegistration::new(Arc::new(waker));
                teller.subscribe(mailbox);
                let notice = keyed_envelope(7);
                let tell = |entry: &mut CapacityRegistration| {
                    reserve_registered_request(
                        mailbox,
                        1,
                        notice,
                        ptr::null_mut(),
                        false,
                        false,
                        crate::actor_caller::local_sender(),
                        Some(entry),
                    )
                };
                assert!(matches!(
                    tell(&mut teller),
                    Err(SendOutcome::TransferPending)
                ));
                assert!(!told.take_ready());
                assert!(matches!(promoted.publish(), SendOutcome::Enqueued));
                assert!(
                    told.take_ready(),
                    "{policy:?}: the publication must wake the pending one-way sender"
                );
                // The queue is whole again, so the policy now decides.
                let decided = tell(&mut teller);
                assert!(!matches!(
                    decided,
                    Err(SendOutcome::TransferPending | SendOutcome::WouldWait)
                ));
                drop(decided);
                hew_msg_envelope_release(notice);
                hew_msg_node_free(hew_mailbox_try_recv(mb));
                hew_mailbox_free(mb);
            }
        }
    }

    #[test]
    fn native_reservation_close_after_commit_consumes_instead_of_rejecting() {
        // SAFETY: the reservation retains its mailbox admission through close.
        unsafe {
            for (policy, forceful) in [
                (HewOverflowPolicy::Fail, false),
                (HewOverflowPolicy::Block, false),
                (HewOverflowPolicy::Fail, true),
                (HewOverflowPolicy::Block, true),
            ] {
                let mailbox = hew_mailbox_new_with_policy(1, policy);
                let envelope = hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let reservation = reserve_registered_request(
                    &*mailbox,
                    1,
                    envelope,
                    ptr::null_mut(),
                    true,
                    false,
                    crate::actor_caller::local_sender(),
                    None,
                )
                .unwrap();
                if forceful {
                    mailbox_close_for_termination(mailbox);
                } else {
                    mailbox_close(mailbox);
                }
                assert!(mailbox_is_closed(mailbox));
                assert_eq!(mailbox_terminate_requested(mailbox), forceful);
                assert_eq!(mailbox_stop_requested(mailbox), forceful);
                assert!(!mailbox_admissions_drained(mailbox));
                assert!(matches!(reservation.publish(), SendOutcome::Enqueued));
                assert!(mailbox_admissions_drained(mailbox));
                assert_eq!(hew_mailbox_len(mailbox), 0);
                hew_mailbox_free(mailbox);
            }
        }
    }

    #[test]
    fn coalescing_refreshes_the_raw_c_payload_view() {
        let _guard = crate::runtime_test_guard();
        MESSAGE_DROP_COUNT.store(0, Ordering::SeqCst);
        COALESCE_TEST_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: the fixture owns the mailbox, raw submission and replacement.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
            hew_mailbox_set_coalesce_config(
                mb,
                Some(first_u64_same_key),
                HewOverflowPolicy::DropNew,
            );
            hew_mailbox_set_message_drop_fn(mb, Some(message_test_drop_glue));
            let key = 7u64;
            assert_eq!(
                hew_mailbox_try_send(mb, 3, (&raw const key).cast_mut().cast(), size_of_val(&key)),
                HewError::Ok as i32,
            );
            let replacement = keyed_envelope(key);
            let payload = (*replacement).payload;
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    replacement,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Coalesced,
            ));
            assert_eq!(MESSAGE_DROP_COUNT.load(Ordering::SeqCst), 1);
            let node = hew_mailbox_try_recv(mb);
            assert_eq!((*node).data, payload);
            assert_eq!((*node).data_size, size_of_val(&key));
            assert_eq!(*(*node).data.cast::<u64>(), key);
            hew_msg_node_free(node);
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 1);
            hew_mailbox_free(mb);
        }
    }

    /// A full coalescing mailbox replaces the queued message its key
    /// supersedes, releasing the superseded payload exactly once, and applies
    /// the declared fallback when nothing matches.
    #[test]
    fn envelope_admission_coalesces_by_key_and_falls_back_on_a_miss() {
        COALESCE_TEST_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: the fixture owns its mailbox and every envelope it makes.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
            hew_mailbox_set_coalesce_config(
                mb,
                Some(first_u64_same_key),
                HewOverflowPolicy::DropNew,
            );
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    keyed_envelope(7),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::HewCallerStamp::actor(41)
                ),
                SendOutcome::Enqueued
            ));
            // Same message type and key: the queued payload is superseded.
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    keyed_envelope(7),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::HewCallerStamp::actor(42)
                ),
                SendOutcome::Coalesced
            ));
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 1);
            assert_eq!(hew_mailbox_len(mb), 1);
            // A different key has nothing to supersede, so `drop_new` discards it.
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    keyed_envelope(9),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Dropped
            ));
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 2);
            // The same key on a different message type never merges.
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    4,
                    keyed_envelope(7),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender()
                ),
                SendOutcome::Dropped
            ));
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 3);
            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!(
                (*node).caller,
                crate::actor_caller::HewCallerStamp::actor(42)
            );
            hew_msg_node_free(node);
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 4);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn coalesce_config_preserves_fast_path_and_concurrent_updates_stay_race_free() {
        let _guard = crate::runtime_test_guard();
        COALESCE_TEST_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: mailbox stays live until senders/receivers finish and join.
        unsafe {
            // Non-Coalesce bounded mailbox must keep `use_slow_path == false`.
            let fast_mb = hew_mailbox_new_bounded(2);
            assert!(!(*fast_mb).use_slow_path);
            hew_mailbox_set_coalesce_config(fast_mb, None, HewOverflowPolicy::DropOld);
            assert!(!(*fast_mb).use_slow_path);
            assert_eq!((*fast_mb).overflow, HewOverflowPolicy::DropNew);

            crate::hew_clear_error();
            hew_mailbox_set_coalesce_config(
                fast_mb,
                Some(first_u64_same_key),
                HewOverflowPolicy::DropOld,
            );
            assert!(!(*fast_mb).use_slow_path);
            assert!(!crate::hew_last_error().is_null());
            assert!(
                (*fast_mb).load_coalesce_match_fn().is_none(),
                "non-coalescing mailbox must ignore coalesce matcher configuration"
            );
            crate::hew_clear_error();
            hew_mailbox_free(fast_mb);

            // Coalesce mailbox updates matcher/drop_fn atomically across threads.
            let mb = hew_mailbox_new_with_policy(4, HewOverflowPolicy::Coalesce);
            assert!((*mb).use_slow_path);
            let mb_send = crate::send_ptr::SendPtr::new(mb);
            let updater = std::thread::spawn(move || {
                let mb_send = mb_send;
                let mb = mb_send.as_ptr();
                for round in 0..32 {
                    let matcher = if round % 2 == 0 {
                        Some(first_u64_same_key as HewCoalesceMatchFn)
                    } else {
                        None
                    };
                    let drop_fn = if round % 2 == 0 {
                        Some(message_test_drop_glue as HewMessageDropFn)
                    } else {
                        None
                    };
                    // SAFETY: main keeps `mb` live until `updater` joins.
                    hew_mailbox_set_coalesce_config(mb, matcher, HewOverflowPolicy::DropNew);
                    hew_mailbox_set_message_drop_fn(mb, drop_fn);
                    std::thread::yield_now();
                }
            });
            for i in 0..32_i32 {
                let val = i;
                let _ = hew_mailbox_try_send(
                    mb,
                    1,
                    (&raw const val).cast_mut().cast(),
                    size_of::<i32>(),
                );
                let node = hew_mailbox_try_recv(mb);
                if !node.is_null() {
                    hew_msg_node_free(node);
                }
            }
            updater.join().expect("config updater panicked");
            loop {
                let node = hew_mailbox_try_recv(mb);
                if node.is_null() {
                    break;
                }
                hew_msg_node_free(node);
            }
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn coalesce_without_matcher_falls_back_gracefully_without_panic() {
        let _guard = crate::runtime_test_guard();
        COALESCE_TEST_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: mailbox and envelopes are uniquely owned by this test.
        unsafe {
            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
            hew_mailbox_set_coalesce_config(mb, None, HewOverflowPolicy::DropNew);
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    keyed_envelope(1),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Enqueued
            ));
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    keyed_envelope(1),
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Dropped
            ));
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 1);

            hew_mailbox_set_coalesce_config(mb, None, HewOverflowPolicy::Fail);
            let third = keyed_envelope(2);
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    third,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Failed
            ));
            hew_msg_envelope_release(third);

            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            hew_msg_node_free(node);
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 3);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn null_mailbox_entry_points_fail_closed() {
        // SAFETY: every guarded FFI/crate entry point must handle null safely.
        unsafe {
            hew_mailbox_set_coalesce_config(ptr::null_mut(), None, HewOverflowPolicy::DropNew);
            hew_mailbox_set_message_drop_fn(ptr::null_mut(), None);
            assert_eq!(
                hew_mailbox_send(ptr::null_mut(), 0, ptr::null_mut(), 0),
                HewError::ErrActorStopped as i32
            );
            assert!(matches!(
                hew_mailbox_send_fire_and_forget(
                    ptr::null_mut(),
                    0,
                    ptr::null_mut(),
                    0,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Closed
            ));
            assert_eq!(
                hew_mailbox_send_with_reply(
                    ptr::null_mut(),
                    0,
                    ptr::null_mut(),
                    0,
                    ptr::null_mut(),
                ),
                HewError::ErrActorStopped as i32
            );
            assert_eq!(
                hew_mailbox_try_send(ptr::null_mut(), 0, ptr::null_mut(), 0),
                HewError::ErrClosed as i32
            );
            hew_mailbox_send_sys(
                ptr::null_mut(),
                HewSysMsg::Exit.as_i32(),
                ptr::null_mut(),
                0,
            );
            assert!(hew_mailbox_try_recv(ptr::null_mut()).is_null());
            assert!(hew_mailbox_try_recv_sys(ptr::null_mut()).is_null());
            assert_eq!(hew_mailbox_has_user_messages(ptr::null_mut()), 0);
            assert_eq!(hew_mailbox_has_messages(ptr::null_mut()), 0);
            assert_eq!(hew_mailbox_len(ptr::null()), 0);
            assert_eq!(hew_mailbox_sys_len(ptr::null()), 0);
            assert_eq!(hew_mailbox_capacity(ptr::null()), 0);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "one stalled-producer scenario drives the user lane, then the system lane"
    )]
    fn terminal_drain_yields_and_retries_through_inconsistent_mpsc_producer() {
        let _runtime = crate::runtime_test_guard();
        let _guard = crate::runtime_test_guard();
        // SAFETY: mailbox stays pinned until all worker threads join.
        unsafe {
            let mb = hew_mailbox_new();
            let reply = crate::reply_channel::hew_reply_channel_new();
            crate::reply_channel::hew_reply_channel_retain(reply);

            let (user_hook, user_entered, user_release) =
                MpscPostSwapPreLinkHookGuard::install(reply.cast());
            let mb_send_user = crate::send_ptr::SendPtr::new(mb);
            let reply_send = crate::send_ptr::SendPtr::new(reply.cast::<c_void>());
            let user_producer = std::thread::spawn(move || {
                let mb_send_user = mb_send_user;
                let reply_send = reply_send;
                assert_eq!(
                    hew_mailbox_send_with_reply(
                        mb_send_user.as_ptr(),
                        5,
                        ptr::null_mut(),
                        0,
                        reply_send.as_ptr(),
                    ),
                    HewError::Ok as i32
                );
            });

            user_entered.wait();
            assert_eq!(
                (*mb).user_fast.try_dequeue(),
                TryDequeueResult::Inconsistent,
                "user fast queue must report Inconsistent during swap-to-link gap"
            );

            let reclaim_started = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
            let reclaim_started_flag = reclaim_started.clone();
            let mb_send_reclaim = crate::send_ptr::SendPtr::new(mb);
            let reclaim_thread = std::thread::spawn(move || {
                let mb_send_reclaim = mb_send_reclaim;
                reclaim_started_flag.store(true, Ordering::Release);
                mailbox_reclaim_queued_terminal(mb_send_reclaim.as_ptr());
            });
            while !reclaim_started.load(Ordering::Acquire) {
                std::thread::yield_now();
            }
            for _ in 0..16 {
                std::thread::yield_now();
            }

            user_release.wait();
            user_producer.join().expect("user producer panicked");
            reclaim_thread.join().expect("terminal reclaim panicked");
            drop(user_hook);

            assert_eq!(hew_mailbox_len(mb), 0);
            assert_eq!(
                crate::reply_channel::hew_reply_channel_failure_kind(reply),
                crate::internal::types::HEW_REPLY_FAIL_ACTOR_STOPPED
            );
            crate::reply_channel::hew_reply_channel_free(reply);

            // System lane: a stalled sys-queue producer must neither allow user
            // queue bypass nor be skipped by terminal reclaim.
            assert_eq!(
                hew_mailbox_send(mb, 11, ptr::null_mut(), 0),
                HewError::Ok as i32
            );
            let (sys_hook, sys_entered, sys_release) =
                MpscPostSwapPreLinkHookGuard::install_system(&*mb);
            let mb_send_sys = crate::send_ptr::SendPtr::new(mb);
            let sys_producer = std::thread::spawn(move || {
                let mb_send_sys = mb_send_sys;
                assert!(mailbox_send_sys_checked(
                    mb_send_sys.as_ptr(),
                    HewSysMsg::Down,
                    ptr::null_mut(),
                    0,
                ));
            });

            sys_entered.wait();
            assert!(
                mailbox_try_recv_with_origin(mb).node.is_null(),
                "transient sys-queue gap must not return or bypass to a user node"
            );
            assert_eq!(hew_mailbox_len(mb), 1);

            let sys_reclaim_started =
                std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
            let sys_reclaim_flag = sys_reclaim_started.clone();
            let mb_send_sys_reclaim = crate::send_ptr::SendPtr::new(mb);
            let sys_reclaim_thread = std::thread::spawn(move || {
                let mb_send_sys_reclaim = mb_send_sys_reclaim;
                sys_reclaim_flag.store(true, Ordering::Release);
                mailbox_reclaim_queued_terminal(mb_send_sys_reclaim.as_ptr());
            });
            while !sys_reclaim_started.load(Ordering::Acquire) {
                std::thread::yield_now();
            }
            for _ in 0..16 {
                std::thread::yield_now();
            }

            sys_release.wait();
            sys_producer.join().expect("sys producer panicked");
            sys_reclaim_thread
                .join()
                .expect("sys terminal reclaim panicked");
            drop(sys_hook);

            assert_eq!(hew_mailbox_sys_len(mb), 0);
            assert!(hew_mailbox_try_recv_sys(mb).is_null());
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn coalesce_replacement_updates_metadata_and_null_data_rejects_nonzero_size() {
        let _guard = crate::runtime_test_guard();
        COALESCE_TEST_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: mailbox, nodes, and envelopes are uniquely owned by this test.
        unsafe {
            let null_node = msg_node_alloc_with_trace(
                9,
                ptr::null(),
                64,
                ptr::null_mut(),
                HewTraceContext::default(),
                crate::actor_caller::local_sender(),
            );
            assert!(
                null_node.is_null(),
                "null payload with non-zero size must fail closed"
            );

            let mb = hew_mailbox_new_with_policy(1, HewOverflowPolicy::Coalesce);
            hew_mailbox_set_coalesce_config(
                mb,
                Some(first_u64_same_key),
                HewOverflowPolicy::DropNew,
            );
            let first = keyed_envelope(7);
            let second = keyed_envelope(7);
            (*first).delivery = crate::call_metadata::fixture(7);
            (*second).delivery = crate::call_metadata::fixture(8);
            let original = (*first).delivery.metadata.clone();
            let replacement = (*second).delivery.metadata.clone();
            assert!(matches!(
                try_admit_native_request(
                    &*mb,
                    3,
                    first,
                    ptr::null_mut(),
                    false,
                    crate::actor_caller::local_sender(),
                ),
                SendOutcome::Enqueued
            ));

            let reservation = reserve_registered_request(
                &*mb,
                3,
                second,
                ptr::null_mut(),
                false,
                false,
                crate::actor_caller::HewCallerStamp::actor(99),
                None,
            )
            .expect("coalesce reservation must succeed");

            let replacement_trace = HewTraceContext {
                trace_id_hi: 0x1111_2222_3333_4444,
                trace_id_lo: 0x5555_6666_7777_8888,
                span_id: 0x9999_AAAA_BBBB_CCCC,
                parent_span_id: 0xDDDD_EEEE_FFFF_0001,
                flags: 0x01,
            };
            (*reservation.node).trace_context = replacement_trace;
            (*reservation.node).payload_class = 2;
            (*reservation.node).cancel_token_handle = 0xDEAD_BEEF_CAFE_0001;

            assert!(matches!(reservation.publish(), SendOutcome::Coalesced));

            assert_eq!(original.strong_count(), 1);
            assert_eq!(replacement.strong_count(), 2);
            let node = hew_mailbox_try_recv(mb);
            assert!(!node.is_null());
            assert_eq!(
                (*node).trace_context.trace_id_hi,
                replacement_trace.trace_id_hi
            );
            assert_eq!(
                (*node).trace_context.trace_id_lo,
                replacement_trace.trace_id_lo
            );
            assert_eq!((*node).trace_context.span_id, replacement_trace.span_id);
            assert_eq!(
                (*node).trace_context.parent_span_id,
                replacement_trace.parent_span_id
            );
            assert_eq!((*node).trace_context.flags, replacement_trace.flags);
            assert_eq!((*node).payload_class, 2);
            assert_eq!((*node).cancel_token_handle, 0xDEAD_BEEF_CAFE_0001);
            hew_msg_node_free(node);
            assert_eq!(replacement.strong_count(), 1);
            assert_eq!(COALESCE_TEST_DROPS.load(Ordering::SeqCst), 2);
            hew_mailbox_free(mb);
        }
    }

    #[test]
    fn null_payload_with_nonzero_size_fails_closed_without_calling_drop_fn() {
        static NULL_REJECT_DROPS: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn count_drop(_msg_type: i32, _data: *mut c_void, _size: usize) {
            NULL_REJECT_DROPS.fetch_add(1, Ordering::SeqCst);
        }

        let _guard = crate::runtime_test_guard();
        NULL_REJECT_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: bounded and unbounded mailboxes are uniquely owned by this test.
        unsafe {
            let full_drop_new = hew_mailbox_new_with_policy(1, HewOverflowPolicy::DropNew);
            hew_mailbox_set_message_drop_fn(full_drop_new, Some(count_drop));
            let val = 1_u64;
            assert_eq!(
                hew_mailbox_send(full_drop_new, 1, (&raw const val).cast_mut().cast(), 8),
                0
            );
            assert_eq!(
                hew_mailbox_send(full_drop_new, 2, ptr::null_mut(), 64),
                HewError::ErrMailboxFull as i32
            );
            assert_eq!(
                hew_mailbox_try_send(full_drop_new, 2, ptr::null_mut(), 64),
                HewError::ErrMailboxFull as i32
            );
            assert_eq!(
                hew_mailbox_send_with_reply(full_drop_new, 2, ptr::null_mut(), 64, ptr::null_mut()),
                HewError::ErrMailboxFull as i32
            );
            assert_eq!(NULL_REJECT_DROPS.load(Ordering::SeqCst), 0);

            let unbounded = hew_mailbox_new();
            hew_mailbox_set_message_drop_fn(unbounded, Some(count_drop));
            assert_ne!(hew_mailbox_send(unbounded, 1, ptr::null_mut(), 64), 0);
            hew_mailbox_send_sys(unbounded, 0, ptr::null_mut(), 64);
            assert_eq!(hew_mailbox_has_messages(unbounded), 0);
            assert_eq!(NULL_REJECT_DROPS.load(Ordering::SeqCst), 0);

            hew_mailbox_free(unbounded);
            assert_eq!(NULL_REJECT_DROPS.load(Ordering::SeqCst), 0);
            hew_mailbox_free(full_drop_new);
            assert_eq!(NULL_REJECT_DROPS.load(Ordering::SeqCst), 1);
        }
    }
}
