//! Host I/O, observe/profiler telemetry, and remote transport hook seam.

use super::imp;
use crate::actor_native::NativeActorCompletion;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::MonitorState;
use crate::monitor::TerminalMonitorReason;
use crate::wake::HewWaker;
use hew_cabi::vec::{HewTypeOwnershipKind, HewValueLayout};
use std::ffi::c_void;
use std::sync::Arc;

/// Optional publication or session admission stored on queued requests.
///
/// Native targets retain the grant until dispatch. On `wasm32` the slot is zero-sized.
pub(crate) type RemoteAdmissionSlot = imp::host_io::RemoteAdmissionSlot;

/// Optional imported-actor wait operation tracked on `HewNativeActorWait`.
///
/// On native targets this wraps an owned [`crate::actor_observe::HewNativeActorObservation`];
/// on `wasm32` it is zero-sized.
pub(crate) type ImportedWaitOperation = imp::host_io::ImportedWaitOperation;

/// Return whether `error_code` represents a cancellation caused by host shutdown.
#[inline]
pub(crate) fn cancelled_by_shutdown(code: i32) -> bool {
    imp::host_io::cancelled_by_shutdown(code)
}

/// Normalize a `main` return status code for process exit semantics.
#[inline]
pub(crate) fn normalize_main_status(source_status: i32) -> i32 {
    imp::host_io::normalize_main_status(source_status)
}

/// Retire registered node-level actor names when an actor terminates.
#[inline]
pub(crate) fn retire_current_actor_names(actor_id: u64) {
    imp::host_io::retire_current_actor_names(actor_id);
}

/// Record a terminal actor crash in the cross-node link probe ledger when active.
#[inline]
pub(crate) fn record_link_probe_terminal(actor_id: u64, terminal: i32) {
    imp::host_io::record_link_probe_terminal(actor_id, terminal);
}

/// Unlink an imported remote actor handle when `target` names an imported peer.
///
/// Returns `true` if `target` was an imported handle and was processed.
#[inline]
pub(crate) fn unlink_imported_actor(current_actor_id: u64, target: HewLocalPidId) -> bool {
    imp::host_io::unlink_imported_actor(current_actor_id, target)
}

/// Compare two actor handles via imported remote identity rules when applicable.
///
/// Returns `Some(true/false)` when role/import identity resolved the pair, or
/// `None` when the handles require ordinary local resolution.
#[inline]
pub(crate) fn imported_actor_handles_identical(
    left: HewLocalPidId,
    right: HewLocalPidId,
) -> Option<bool> {
    imp::host_io::imported_actor_handles_identical(left, right)
}

/// Release this node's grant when `token` is an imported actor: `stop` and
/// `terminate` never end an actor another node owns.
///
/// Returns `true` if `target` was an imported handle.
#[inline]
pub(crate) fn release_imported_actor(token: HewLocalPidId) -> bool {
    imp::host_io::release_imported_actor(token)
}

/// Attempt to start a native wait on an imported actor handle.
///
/// # Safety
/// `waker` must obey the retained native wake descriptor contract.
#[inline]
pub(crate) unsafe fn try_start_imported_actor_wait(
    token: HewLocalPidId,
    waker: *const HewWaker,
) -> Option<(Arc<NativeActorCompletion>, ImportedWaitOperation)> {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::try_start_imported_actor_wait(token, waker) }
}

/// Snapshot and remove any remote watchers registered against `actor_id`.
pub(crate) type RemoteMonitorWatcherBatch = imp::host_io::RemoteMonitorWatcherBatch;

/// Claim remote watchers recorded for `actor_id` inside `state` on native targets.
#[inline]
pub(crate) fn take_remote_watchers_for_actor(
    state: &MonitorState,
    actor_id: u64,
) -> RemoteMonitorWatcherBatch {
    imp::host_io::take_remote_watchers_for_actor(state, actor_id)
}

/// Fan out remote `DOWN` notices to previously claimed remote watchers.
#[inline]
pub(crate) fn fan_out_remote_monitor_down(
    watchers: RemoteMonitorWatcherBatch,
    reason: TerminalMonitorReason,
    close_fault: Option<&(i32, String)>,
) {
    imp::host_io::fan_out_remote_monitor_down(watchers, reason, close_fault);
}

/// Resolve a remote notification target description for crash reporting.
#[inline]
pub(crate) fn remote_crash_origin(
    link_target: Option<crate::monitor::HewNotificationTarget>,
) -> String {
    imp::host_io::remote_crash_origin(link_target)
}

/// Wait on the observe attribution barrier, returning 0 on success or negative
/// error code on failure/timeout.
#[inline]
pub(crate) fn observe_barrier() -> i64 {
    imp::host_io::observe_barrier()
}

/// Read a target-dependent host or scheduler observability gauge/counter.
#[inline]
pub(crate) fn read_host_observe_u64(name: &str) -> Option<u64> {
    imp::host_io::read_host_observe_u64(name)
}

/// Snapshot `(supervisor_label, child_label, restarts)` rows when supported.
#[inline]
pub(crate) fn supervisor_restarts_by_child_snapshot() -> Vec<(String, String, u64)> {
    imp::host_io::supervisor_restarts_by_child_snapshot()
}

/// Target-specific remote state attached to an actor observation handle.
///
/// Zero-sized on `wasm32`.
pub(crate) type RemoteActorObservation = imp::host_io::RemoteActorObservation;

/// Capture the initial target-specific state for a new actor observation. A
/// link made with `LinkPartition.Unlink` passes `unlink_on_partition`.
#[inline]
pub(crate) fn new_remote_actor_observation(unlink_on_partition: bool) -> RemoteActorObservation {
    imp::host_io::new_remote_actor_observation(unlink_on_partition)
}

/// Poll a native imported observation, returning `None` when handled locally.
#[inline]
pub(crate) fn poll_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
) -> Option<bool> {
    imp::host_io::poll_imported_observation(obs)
}

/// Retire imported observation setup state on drop; returns `true` when the
/// observation owned remote setup state and handled cleanup.
#[inline]
pub(crate) fn retire_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
) -> bool {
    imp::host_io::retire_imported_observation(obs)
}

/// Start monitoring/linking an imported remote actor if `token` resolves to one.
///
/// Returns `true` when `token` named an imported remote actor and started setup.
///
/// # Safety
/// `waker` must remain a live borrowed wake descriptor throughout registration.
#[inline]
pub(crate) unsafe fn try_start_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
    token: HewLocalPidId,
    waker: *const HewWaker,
) -> bool {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::try_start_imported_observation(obs, token, waker) }
}

/// Target-specific call state for imported remote actor invocations.
pub(crate) type ImportedActorCall = imp::host_io::ImportedActorCall;

/// Target-specific registry of imported actor descriptors stored inside `LocalHandles`.
pub(crate) type ImportedActorRegistry = imp::host_io::ImportedActorRegistry;

/// Unregister any node-level actor names during actor teardown.
///
/// # Safety
/// Must be called only while tearing down `actor_id` after dispatch quiescence.
#[inline]
pub(crate) unsafe fn unregister_actor_names(actor_id: u64) {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::unregister_actor_names(actor_id) };
}

/// Return the environment only when the caller must run the job inline.
/// Otherwise the pool owns it or the request already reports rejection.
#[inline]
pub(crate) fn try_submit_offload_job(
    operation: &Arc<crate::async_io::HewAsyncIo>,
    env: crate::async_io::offload::OffloadEnv,
) -> Option<crate::async_io::offload::OffloadEnv> {
    imp::host_io::try_submit_offload_job(operation, env)
}

/// Start an asynchronous native sink finish operation; returns `true` when
/// completed or deferred asynchronously via native reactor/pool hooks.
///
/// # Safety
/// `waker` must remain live for the duration of native sink finish setup.
#[inline]
pub(crate) unsafe fn start_async_sink_finish(
    sink_ref: &crate::stream::HewSink,
    operation: &Arc<crate::async_io::HewAsyncIo>,
    waker: *const HewWaker,
) -> bool {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::start_async_sink_finish(sink_ref, operation, waker) }
}

/// Extract diagnostic failure detail from a failed async sink finish operation.
///
/// # Safety
/// `operation` must remain a live quiescent [`crate::async_io::HewAsyncIo`].
#[inline]
pub(crate) unsafe fn async_sink_cleanup_fault_message(
    operation: *const crate::async_io::HewAsyncIo,
) -> Option<String> {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::async_sink_cleanup_fault_message(operation) }
}

/// Start reading one line from standard input via reactor or blocking WASI stdin.
///
/// # Safety
/// `waker` must be null or a valid borrowed [`HewWaker`] descriptor.
#[inline]
pub(crate) unsafe fn start_stdin_read_line(
    waker: *const HewWaker,
) -> *const crate::async_io::HewAsyncIo {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::start_stdin_read_line(waker) }
}

/// Target-specific retained host runtime lease held by [`crate::host_call::HewHostCall`].
pub(crate) type HostRuntimeLease = imp::host_io::HostRuntimeLease;

/// Attempt to initiate a checked actor call against an imported remote service.
///
/// # Safety
/// `envelope` must be either null or a valid owned [`crate::mailbox::HewMsgEnvelope`]
/// whose transfer ownership passes to the returned [`ImportedActorCall`]; `waker`
/// must remain a live borrowed wake descriptor.
#[expect(
    clippy::too_many_arguments,
    reason = "forwarding checked call ABI parameters without allocating an intermediate descriptor"
)]
#[inline]
pub(crate) unsafe fn try_start_imported_actor_call(
    token: HewLocalPidId,
    dispatch: *const std::ffi::c_void,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply_size: usize,
    deadline_ns: i64,
    waker: *const HewWaker,
    kind: crate::request_state::RequestKind,
) -> Option<ImportedActorCall> {
    // SAFETY: forwarded from caller contract.
    unsafe {
        imp::host_io::try_start_imported_actor_call(
            token,
            dispatch,
            message,
            envelope,
            reply_size,
            deadline_ns,
            waker,
            kind,
        )
    }
}

/// Refuse a direct one-way submission targeting an imported remote actor.
/// Returns `None` for local actors without touching the node registry when no
/// node hooks are installed.
#[inline]
pub(crate) fn refuse_direct_imported_actor(
    token: HewLocalPidId,
    dispatch: *const std::ffi::c_void,
    message: i32,
) -> Option<crate::internal::types::AskError> {
    imp::host_io::refuse_direct_imported_actor(token, dispatch, message)
}

/// Whether `token` currently resolves to an imported remote actor.
#[inline]
pub(crate) fn is_imported_actor(token: HewLocalPidId) -> bool {
    imp::host_io::is_imported_actor(token)
}

#[derive(Clone, Copy)]
pub(super) enum ReadYield {
    Content,
    #[cfg(not(target_arch = "wasm32"))]
    Connection,
    #[cfg(not(target_arch = "wasm32"))]
    Readiness,
}

#[derive(Clone, Copy)]
pub(crate) struct StreamAsyncIo(pub(super) *const crate::async_io::HewAsyncIo);

// SAFETY: only accessed under `HewNativeStream`'s exclusive poll/cleanup/drop contract.
unsafe impl Send for StreamAsyncIo {}
// SAFETY: concurrent observers only access `HewNativeStream`'s immutable wake header.
unsafe impl Sync for StreamAsyncIo {}

impl StreamAsyncIo {
    /// # Safety
    /// The operation is retained through this exclusive take.
    pub(crate) unsafe fn take_read_failure(&self) -> Option<crate::async_io::IoFailure> {
        // SAFETY: forwarded from caller.
        crate::async_io::take_read_failure(unsafe { &*self.0 })
    }

    /// # Safety
    /// Operation retains a live creator-owned reference through this walk.
    #[inline]
    pub(crate) unsafe fn visit_stream_content(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: forwarded from caller contract.
        unsafe { (*self.0).visit_stream_content(visitor) }
    }

    /// # Safety
    /// Caller owns the final creator reference returned by start.
    #[inline]
    pub(crate) unsafe fn free(self) {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::async_io::hew_async_io_free(self.0) };
    }

    /// # Safety
    /// Caller owns a live exclusive operation reference.
    #[inline]
    pub(crate) unsafe fn failure_trap(&self) -> Option<i32> {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::async_io::failure_trap(self.0) }
    }

    /// # Safety
    /// Caller owns a live exclusive operation reference.
    #[inline]
    pub(crate) unsafe fn failure_message(&self) -> Option<String> {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::async_io::failure_message(self.0) }
    }

    /// # Safety
    /// Caller owns a live exclusive operation reference.
    #[inline]
    pub(crate) unsafe fn cancel(&self) {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::async_io::hew_async_io_cancel(self.0) };
    }

    /// # Safety
    /// Caller owns a live exclusive operation reference and `waker` remains live.
    #[inline]
    pub(crate) unsafe fn cleanup_status(&self, waker: *const HewWaker) -> i32 {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::async_io::hew_async_io_cleanup_status(self.0, waker) }
    }
}

pub(crate) struct StreamIoFields {
    pub(crate) transport: bool,
    pub(super) yields: ReadYield,
    /// Signed offset applied to the async operation's committed byte count on
    /// timeout: negative when draining a prior `try_send` prefix, positive when
    /// continuing after a partial direct write of this item.
    pub(super) committed_offset: isize,
    pub(super) content: Option<crate::async_io::content::ContentView>,
    pub(super) read_content: Option<Arc<crate::async_io::content::Content>>,
}

impl StreamIoFields {
    pub(crate) fn set_content(&mut self, content: Arc<crate::async_io::content::Content>) {
        self.read_content = Some(content);
    }
    pub(crate) const EMPTY: Self = Self {
        transport: false,
        yields: ReadYield::Content,
        committed_offset: 0,
        content: None,
        read_content: None,
    };

    #[inline]
    pub(crate) fn committed_offset(&self) -> isize {
        self.committed_offset
    }

    #[inline]
    pub(crate) fn has_write_content(&self) -> bool {
        self.content.is_some()
    }

    /// # Safety
    /// `visitor` must be a valid managed storage visitor and state access must be exclusive.
    #[inline]
    pub(crate) unsafe fn visit(
        &mut self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        if let Some(content) = &self.read_content {
            // SAFETY: forwarded from caller contract.
            let status = unsafe { content.visit(visitor) };
            if status != 0 {
                return status;
            }
        }
        if let Some(content) = &mut self.content {
            // SAFETY: forwarded from caller contract.
            let status = unsafe { content.visit(visitor) };
            if status != 0 {
                return status;
            }
        }
        0
    }

    /// # Safety
    /// Operation retains this live `StreamAsyncIo` request and exclusive state access.
    #[inline]
    pub(crate) unsafe fn poll_io(
        &mut self,
        io: StreamAsyncIo,
        layout_size: usize,
    ) -> (i32, Option<Vec<u8>>) {
        #[cfg(target_arch = "wasm32")]
        let _ = layout_size;
        // SAFETY: the operation owns this live async request.
        unsafe {
            match self.yields {
                ReadYield::Content => {
                    let (status, content) = crate::async_io::take_managed_stream_item(io.0);
                    self.read_content = content;
                    (
                        if status == 4 && !self.transport {
                            3
                        } else {
                            status
                        },
                        None,
                    )
                }
                #[cfg(not(target_arch = "wasm32"))]
                ReadYield::Connection => crate::async_io::take_accepted_item(io.0, layout_size),
                #[cfg(not(target_arch = "wasm32"))]
                ReadYield::Readiness => crate::async_io::take_readiness_item(io.0),
            }
        }
    }

    /// # Safety
    /// Caller holds exclusive operation access; `out` is a writable slot for `layout`.
    #[inline]
    pub(crate) unsafe fn take_read_content(
        &mut self,
        layout: &HewValueLayout,
        out: *mut c_void,
        fault: &mut *mut crate::fault::HewFault,
    ) -> Option<i32> {
        let content = self.read_content.as_ref()?;
        let owner = content.owner();
        let Ok(reservation) = owner
            .as_ref()
            .map(|owner| owner.reserve_new(content.len() as u64))
            .transpose()
        else {
            *fault = crate::fault::hew_fault_new(crate::internal::types::HEW_TRAP_HEAP_EXCEEDED);
            return Some(3);
        };
        // SAFETY: the temporary content image is decoded into the caller's unpublished slot.
        let status = unsafe {
            crate::channel_common::decode_elem_envelope(
                Some(content.to_vec()),
                out,
                layout,
                "native stream read",
            )
        };
        if status == 1 {
            if let Some(reservation) = reservation {
                // The decoded value is a copy of the content image, and its
                // constructor can round a short read up to a minimum capacity,
                // so only the account's limit refuses it.
                // SAFETY: decoding initialized `out` with the descriptor used for this reservation.
                if let Err(failure) = unsafe { reservation.commit_copy(layout, out) } {
                    // SAFETY: decoding initialized `out`, and its charge was released.
                    *fault = unsafe {
                        crate::channel_common::discard_refused_elem(layout, out, failure)
                    };
                    return Some(3);
                }
            }
            self.read_content = None;
        }
        Some(if self.transport && status == 1 {
            crate::stream::TransportPayload::Bytes as i32
        } else {
            status
        })
    }
}

pub(super) fn content_layout(layout: &HewValueLayout) {
    if !matches!(
        layout.ownership_kind,
        HewTypeOwnershipKind::String | HewTypeOwnershipKind::Bytes
    ) {
        crate::channel_common::abort_elem_witness(
            "native content stream",
            "content backing requires a string or bytes witness",
        );
    }
}

/// Target-specific result of a non-blocking stream write attempt.
pub(crate) type StreamImmediate = imp::host_io::StreamImmediate;

/// Begin a stream read on a native I/O producer or the synchronous WASI host.
/// # Safety
/// `stream` must be an exclusively borrowed [`crate::stream::HewStream`],
/// `parent` null or live for construction, and `waker` a live borrowed descriptor.
#[inline]
pub(crate) unsafe fn start_stream_read(
    stream: *mut crate::stream::HewStream,
    layout: HewValueLayout,
    parent: *mut crate::coro_state::HewCoroState,
    waker: *const HewWaker,
) -> (StreamAsyncIo, StreamIoFields) {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::start_stream_read(stream, layout, parent, waker) }
}

/// Perform one non-parking capacity attempt for a legacy content sink.
///
/// # Safety
/// The caller must hold the underlying sender gate and pass initialized `data`
/// matching `layout`.
#[inline]
pub(crate) unsafe fn try_nonblocking_stream_write(
    sink: *mut crate::stream::HewSink,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> Result<(StreamImmediate, StreamIoFields), i32> {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::try_nonblocking_stream_write(sink, data, layout, parent) }
}

/// Try to send a `<= 64 KiB` TCP `bytes` write directly on the caller's turn.
#[inline]
pub(crate) unsafe fn try_direct_tcp_write(
    sink: *mut crate::stream::HewSink,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> bool {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::try_direct_tcp_write(sink, data, layout, parent) }
}

/// Attempt to start a reactor-backed write on an open legacy content sink.
///
/// Returns `None` when the sink is closed, pipe-backed, or running on `wasm32`.
///
/// # Safety
/// The caller must retain the exclusive sink loan, live `waker`, initialized `data`
/// matching `layout`, and optional `parent`.
#[inline]
pub(crate) unsafe fn try_start_sink_reactor_write(
    sink: *mut crate::stream::HewSink,
    waker: *const HewWaker,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
    direct: hew_cabi::sink::DirectWriteAttempt,
) -> Option<Result<(StreamAsyncIo, StreamIoFields), i32>> {
    // SAFETY: forwarded from caller contract.
    unsafe { imp::host_io::try_start_sink_reactor_write(sink, waker, data, layout, parent, direct) }
}

/// Fail-closed abort when a stream operation unexpectedly lacks a pipe backing.
#[inline]
pub(crate) fn missing_stream_pipe_backing(operation: &str) -> ! {
    imp::host_io::missing_stream_pipe_backing(operation)
}

#[cfg(test)]
mod tests {
    use super::StreamIoFields;
    use crate::async_io::content::Content;
    use crate::owned_value_budget::{with_value_owner, ValueOwner};

    /// A read shorter than the bytes constructor's minimum capacity is
    /// published at that capacity, charged within the account's limit, and
    /// refunded when the value is dropped.
    #[test]
    fn short_read_is_published_at_its_rounded_capacity() {
        let layout = hew_cabi::value::HewValueLayout {
            ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Bytes,
            ..crate::layout_intrinsics::hew_layout_val_bytes
        };
        let owner = Some(ValueOwner::new(Some(64)));
        let mut fields = StreamIoFields::EMPTY;
        fields.set_content(Content::new(vec![1, 2, 3], owner.clone()).unwrap());
        let mut out = crate::bytes::BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        let mut fault = std::ptr::null_mut();
        // SAFETY: `out` is a writable bytes slot for this layout.
        let status =
            unsafe { fields.take_read_content(&layout, (&raw mut out).cast(), &mut fault) };
        assert_eq!(status, Some(1));
        assert!(fault.is_null());
        assert_eq!(out.len, 3);
        let charged = owner.as_ref().unwrap().live_bytes();
        // SAFETY: `out` holds a live published backing.
        let capacity = u64::from(unsafe { crate::bytes::capacity(out.ptr) });
        assert_eq!(
            charged, capacity,
            "the published value is charged for the storage it holds"
        );
        assert!(charged > 3);
        // SAFETY: `out` holds the initialized published value.
        with_value_owner(&owner, || unsafe {
            layout.drop_fn.unwrap()((&raw mut out).cast());
        });
        assert_eq!(owner.as_ref().unwrap().live_bytes(), 0);
    }
}
