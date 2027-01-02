//! Native host I/O, observe/profiler, and remote transport hooks.

use crate::actor_native::NativeActorCompletion;
use crate::internal::types::AskError;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::TerminalMonitorReason;
use crate::monitor::{MonitorState, RemoteWatcherTarget};
use crate::node_hooks;
use crate::platform::host_io::{content_layout, ReadYield, StreamAsyncIo, StreamIoFields};
use crate::wake::HewWaker;
use hew_cabi::vec::{HewTypeOwnershipKind, HewValueLayout};
use std::ffi::c_void;
use std::sync::Arc;

// Keep the network implementation behind this seam. Ordinary direct calls
// carry the empty slot and never allocate a grant.
trait Admission: std::fmt::Debug + Send + Sync {
    fn authenticated(&self) -> bool;
    fn dispatch(
        &self,
        claim: &mut dyn FnMut() -> Result<u8, u8>,
    ) -> Result<Result<u8, u8>, AskError>;
}

impl Admission for crate::lifetime::local_handles::PublicationAuthority {
    fn authenticated(&self) -> bool {
        false
    }

    fn dispatch(
        &self,
        claim: &mut dyn FnMut() -> Result<u8, u8>,
    ) -> Result<Result<u8, u8>, AskError> {
        self.claim(claim).ok_or(AskError::StaleRef)
    }
}

impl Admission for crate::hew_node::service::RemoteAdmission {
    fn authenticated(&self) -> bool {
        true
    }

    fn dispatch(
        &self,
        claim: &mut dyn FnMut() -> Result<u8, u8>,
    ) -> Result<Result<u8, u8>, AskError> {
        self.claim(claim)
    }
}

#[derive(Debug)]
pub(crate) struct RemoteAdmissionSlot(Option<Box<dyn Admission>>);

impl RemoteAdmissionSlot {
    pub(crate) const NONE: Self = Self(None);

    #[inline]
    pub(crate) fn from_native(
        admission: Option<crate::hew_node::service::RemoteAdmission>,
    ) -> Self {
        Self(admission.map(|grant| Box::new(grant) as Box<dyn Admission>))
    }

    #[inline]
    pub(crate) fn is_some(&self) -> bool {
        self.0.is_some()
    }

    pub(crate) fn authenticated(&self) -> bool {
        self.0.as_ref().is_some_and(|grant| grant.authenticated())
    }

    /// Inbound calls already carry their session grant. Local descriptor
    /// calls inherit the publication through which the target was acquired.
    pub(crate) fn through_target(self, token: HewLocalPidId, message: i32) -> (Self, i32) {
        if !self.is_some() {
            if let Some(grant) = crate::lifetime::local_handles::lookup_authority(token) {
                let message = grant.provider_message(message);
                return (Self(Some(Box::new(grant))), message);
            }
        }
        (self, message)
    }

    #[inline]
    pub(crate) fn claim(
        &self,
        mut claim_fn: impl FnMut() -> Result<u8, u8>,
    ) -> Result<Result<u8, u8>, AskError> {
        if let Some(admission) = &self.0 {
            admission.dispatch(&mut claim_fn)
        } else {
            Ok(claim_fn())
        }
    }
}

#[derive(Debug)]
pub(crate) struct ImportedWaitOperation(
    Option<Box<crate::actor_observe::HewNativeActorObservation>>,
);

impl ImportedWaitOperation {
    pub(crate) const NONE: Self = Self(None);

    /// # Safety
    /// The unique wait owner must serialize polls of its setup operation.
    #[inline]
    pub(crate) unsafe fn poll(&mut self) {
        if let Some(operation) = &mut self.0 {
            // SAFETY: forwarded from caller contract.
            unsafe { crate::actor_observe::observation_is_set_up(&raw mut **operation) };
        }
    }
}

#[inline]
pub(crate) fn cancelled_by_shutdown(code: i32) -> bool {
    code == crate::fault::HEW_FAULT_CANCELLED
        && (crate::shutdown::hew_is_shutting_down() != 0 || crate::program_end::is_ending())
}

#[inline]
pub(crate) fn normalize_main_status(source_status: i32) -> i32 {
    crate::exit_status::to_process_exit_byte(i64::from(source_status))
}

#[inline]
pub(crate) fn retire_current_actor_names(actor_id: u64) {
    if let Some(hooks) = node_hooks::get() {
        (hooks.retire_actor)(actor_id);
    }
}

#[inline]
pub(crate) fn record_link_probe_terminal(actor_id: u64, terminal: i32) {
    crate::link::record_link_probe_terminal(actor_id, terminal);
}

pub(crate) fn unlink_imported_actor(current_actor_id: u64, target: HewLocalPidId) -> bool {
    let Some(imported) = crate::lifetime::local_handles::current_imported_actor(target) else {
        return false;
    };
    let Some(hooks) = node_hooks::get() else {
        return false;
    };
    for (id, authority) in crate::runtime::rt_current()
        .monitors
        .remove_imported_links(current_actor_id, imported.identity())
    {
        (hooks.cleanup)(imported.identity(), authority, id, true);
    }
    true
}

pub(crate) fn imported_actor_handles_identical(
    left: HewLocalPidId,
    right: HewLocalPidId,
) -> Option<bool> {
    if crate::lifetime::local_handles::current_actor_role_owner_slot(left).is_some()
        || crate::lifetime::local_handles::current_actor_role_owner_slot(right).is_some()
    {
        return Some(false);
    }
    let left_import = crate::lifetime::local_handles::current_imported_actor(left);
    let right_import = crate::lifetime::local_handles::current_imported_actor(right);
    match (left_import, right_import) {
        (Some(left), Some(right)) => Some(left.identity() == right.identity()),
        (Some(imported), None) => {
            Some((node_hooks::get()?.identity)(right) == Some(imported.identity()))
        }
        (None, Some(imported)) => {
            Some((node_hooks::get()?.identity)(left) == Some(imported.identity()))
        }
        (None, None) => None,
    }
}

/// `stop` or `terminate` on an imported value releases this node's grant;
/// false when `token` is not an imported actor.
pub(crate) fn release_imported_actor(token: HewLocalPidId) -> bool {
    crate::lifetime::local_handles::current_imported_actor(token)
        .map(|imported| imported.release())
        .is_some()
}

pub(crate) unsafe fn try_start_imported_actor_wait(
    token: HewLocalPidId,
    waker: *const HewWaker,
) -> Option<(Arc<NativeActorCompletion>, ImportedWaitOperation)> {
    let imported = crate::lifetime::local_handles::current_imported_actor(token)?;
    if imported.is_released() {
        // A released grant has ended for this node, as a stopped local actor has.
        let completion = Arc::new(NativeActorCompletion::default());
        completion.finish(0);
        return Some((completion, ImportedWaitOperation::NONE));
    }
    // SAFETY: forwarded live wake descriptor contract.
    let (completion, mut operation) = unsafe { (node_hooks::get()?.wait)(&imported, waker) };
    operation.transport.service = Some(imported);
    Some((completion, ImportedWaitOperation(Some(operation))))
}

pub(crate) type RemoteMonitorWatcherBatch = Vec<RemoteWatcherTarget>;

pub(crate) fn take_remote_watchers_for_actor(
    state: &MonitorState,
    actor_id: u64,
) -> RemoteMonitorWatcherBatch {
    state.take_remote_watchers(crate::pid::hew_pid_serial(actor_id))
}

#[inline]
pub(crate) fn fan_out_remote_monitor_down(
    watchers: RemoteMonitorWatcherBatch,
    reason: TerminalMonitorReason,
    close_fault: Option<&(i32, String)>,
) {
    if let Some(hooks) = node_hooks::get() {
        (hooks.notify)(watchers, reason, close_fault);
    }
}

pub(crate) fn remote_crash_origin(
    link_target: Option<crate::monitor::HewNotificationTarget>,
) -> String {
    link_target
        .and_then(crate::monitor::HewNotificationTarget::remote_location)
        .map_or_else(String::new, |location| {
            format!("hew:   while handling link exit from remote {location}\n")
        })
}

#[inline]
pub(crate) fn observe_barrier() -> i64 {
    // The driver's one thread publishes attribution as each dispatch ends, and
    // no dispatch could end while it waited here.
    if crate::driver::active() {
        return crate::observe::OBSERVE_BARRIER_OK;
    }
    crate::observe::native_observe_barrier()
}

pub(crate) fn read_host_observe_u64(name: &str) -> Option<u64> {
    match name {
        "scheduler.workers" => Some(crate::scheduler::hew_sched_metrics_worker_count()),
        "scheduler.queue_depth" => Some(crate::scheduler::hew_sched_metrics_queue_depth()),
        "scheduler.steals_total" => Some(crate::scheduler::hew_sched_metrics_steals()),
        _ => crate::hew_node::observe_metric(name),
    }
}

#[cfg(feature = "profiler")]
#[inline]
pub(crate) fn supervisor_restarts_by_child_snapshot() -> Vec<(String, String, u64)> {
    crate::supervisor::restarts_by_child_snapshot()
}

#[cfg(not(feature = "profiler"))]
#[inline]
pub(crate) fn supervisor_restarts_by_child_snapshot() -> Vec<(String, String, u64)> {
    Vec::new()
}

pub(crate) struct RemoteActorObservation {
    /// A temporary source expression can release its last handle before
    /// the issuer receives the observation request.
    pub(crate) service: Option<Arc<crate::hew_node::service_api::ImportedService>>,
    pub(crate) pending: Option<(u64, Arc<crate::hew_node::PendingReply>)>,
    pub(crate) timer: *mut crate::coro_sleep::HewCoroSleep,
    pub(crate) remote: Option<(
        crate::node_identity::Location,
        crate::monitor::ObservationAuthority,
    )>,
    pub(crate) policy: u8,
    pub(crate) completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
}

impl RemoteActorObservation {
    pub(crate) const EMPTY: Self = Self {
        service: None,
        pending: None,
        timer: std::ptr::null_mut(),
        remote: None,
        policy: 0,
        completion: None,
    };
}

#[inline]
pub(crate) fn new_remote_actor_observation(unlink_on_partition: bool) -> RemoteActorObservation {
    RemoteActorObservation {
        policy: if unlink_on_partition {
            crate::link::LINK_PARTITION_UNLINK
        } else {
            crate::link::LINK_PARTITION_CRASH
        },
        ..RemoteActorObservation::EMPTY
    }
}

#[inline]
pub(crate) fn poll_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
) -> Option<bool> {
    Some((node_hooks::get()?.poll_observation)(obs))
}

#[inline]
pub(crate) fn retire_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
) -> bool {
    node_hooks::get().is_some_and(|hooks| (hooks.retire_observation)(obs))
}

#[inline]
pub(crate) unsafe fn try_start_imported_observation(
    obs: &mut crate::actor_observe::HewNativeActorObservation,
    token: HewLocalPidId,
    waker: *const HewWaker,
) -> bool {
    let Some(imported) = crate::lifetime::local_handles::current_imported_actor(token) else {
        return false;
    };
    let Some(hooks) = node_hooks::get() else {
        return false;
    };
    // SAFETY: forwarded live wake descriptor contract.
    unsafe {
        (hooks.observe)(obs, &imported, waker);
    }
    obs.transport.service = Some(imported);
    true
}

pub(crate) struct ImportedActorCall {
    /// Retain the lookup grant through request delivery and cancellation.
    service: Arc<crate::hew_node::service_api::ImportedService>,
    hooks: &'static node_hooks::NodeHooks,
    operation: *mut crate::hew_node::HewRemoteCall,
    request: *mut crate::mailbox::HewMsgEnvelope,
}

impl std::fmt::Debug for ImportedActorCall {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ImportedActorCall")
            .field("target", &self.service.identity())
            .finish_non_exhaustive()
    }
}

impl ImportedActorCall {
    /// # Safety
    /// Caller guarantees serialized storage visitation outside concurrent polls.
    #[inline]
    pub(crate) unsafe fn visit_managed(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        if self.request.is_null() {
            0
        } else {
            // SAFETY: request is a live CoW envelope retained until cleanup.
            unsafe { crate::cow_envelope::visit_managed(self.request.cast(), visitor) }
        }
    }

    /// Where this call's request went, for a probe that follows it.
    pub(crate) fn remote_escape(
        &self,
    ) -> Option<Arc<dyn crate::actor_native::wait_graph::remote::Escape>> {
        // SAFETY: this call owns its live remote operation.
        unsafe { self.operation.as_ref() }.and_then(self.hooks.escape)
    }

    #[inline]
    pub(crate) fn failure_snapshot(&self) -> Option<Arc<crate::failure_snapshot::FailureSnapshot>> {
        // SAFETY: this call owns its live remote operation.
        unsafe { self.operation.as_ref() }.and_then(|call| call.failure.clone())
    }

    /// # Safety
    /// Caller owns exclusive cleanup transition for this call.
    #[inline]
    pub(crate) unsafe fn prepare_cleanup(&mut self) -> *mut crate::mailbox::HewMsgEnvelope {
        // SAFETY: `self.operation` is owned by this route and freed at most once.
        unsafe {
            (self.hooks.free)(std::mem::replace(&mut self.operation, std::ptr::null_mut()));
        }
        std::mem::replace(&mut self.request, std::ptr::null_mut())
    }

    /// # Safety
    /// This call exclusively drives the imported operation.
    #[inline]
    pub(crate) unsafe fn poll(&self) -> i32 {
        // SAFETY: forwarded from caller contract.
        unsafe { (self.hooks.poll)(self.operation) }
    }

    /// # Safety
    /// The imported operation is ready and `output` holds caller reply storage.
    #[inline]
    pub(crate) unsafe fn take_outcome(
        &self,
        output: *mut std::ffi::c_void,
    ) -> crate::request_state::RequestOutcome {
        // SAFETY: forwarded from caller contract.
        unsafe { (self.hooks.take)(self.operation, output) }
    }

    #[inline]
    pub(crate) fn detach_request(&mut self) -> *mut crate::mailbox::HewMsgEnvelope {
        std::mem::replace(&mut self.request, std::ptr::null_mut())
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "forwarding checked call ABI parameters without intermediate allocation"
)]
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
    let hooks = node_hooks::get()?;
    let service = crate::lifetime::local_handles::current_imported_actor(token)?;
    // SAFETY: caller transfers `envelope` and borrows `waker` across initiation.
    let operation = unsafe {
        (hooks.call)(
            &service,
            dispatch,
            message,
            envelope,
            reply_size,
            deadline_ns,
            waker,
            kind,
        )
    };
    Some(ImportedActorCall {
        service,
        hooks,
        operation,
        request: envelope,
    })
}

#[inline]
pub(crate) fn refuse_direct_imported_actor(
    token: HewLocalPidId,
    dispatch: *const std::ffi::c_void,
    message: i32,
) -> Option<crate::internal::types::AskError> {
    let hooks = node_hooks::get()?;
    let service = crate::lifetime::local_handles::current_imported_actor(token)?;
    Some((hooks.refuse_direct)(&service, dispatch, message))
}

#[inline]
pub(crate) fn is_imported_actor(token: HewLocalPidId) -> bool {
    node_hooks::get().is_some()
        && crate::lifetime::local_handles::current_imported_actor(token).is_some()
}

pub(crate) struct ImportedActorBinding {
    references: usize,
    service: Arc<crate::hew_node::service_api::ImportedService>,
}

pub(crate) struct DroppedImportedActor(Option<ImportedActorBinding>);

impl DroppedImportedActor {
    #[inline]
    pub(crate) fn is_some(&self) -> bool {
        self.0.is_some()
    }
}

#[derive(Default)]
pub(crate) struct ImportedActorRegistry {
    bindings: std::collections::HashMap<HewLocalPidId, ImportedActorBinding>,
}

impl ImportedActorRegistry {
    #[inline]
    pub(crate) fn insert(
        &mut self,
        token: HewLocalPidId,
        service: Arc<crate::hew_node::service_api::ImportedService>,
    ) {
        self.bindings.insert(
            token,
            ImportedActorBinding {
                references: 1,
                service,
            },
        );
    }

    #[inline]
    pub(crate) fn clone_service(
        &self,
        token: HewLocalPidId,
    ) -> Option<Arc<crate::hew_node::service_api::ImportedService>> {
        self.bindings
            .get(&token)
            .map(|binding| Arc::clone(&binding.service))
    }

    #[inline]
    pub(crate) fn retain(&mut self, token: HewLocalPidId) -> bool {
        let Some(binding) = self.bindings.get_mut(&token) else {
            return false;
        };
        binding.references = binding
            .references
            .checked_add(1)
            .expect("actor descriptor reference count overflow");
        true
    }

    #[inline]
    pub(crate) fn release(&mut self, token: HewLocalPidId) -> DroppedImportedActor {
        let remove = self.bindings.get_mut(&token).and_then(|binding| {
            binding.references -= 1;
            (binding.references == 0).then_some(())
        });
        DroppedImportedActor(remove.and_then(|()| self.bindings.remove(&token)))
    }
}

unsafe extern "C" fn run_offload_job(context: *mut std::ffi::c_void) {
    use crate::async_io::offload::OffloadEnv;
    use crate::async_io::{IoProducer, IoValue};

    // SAFETY: a successful submit transfers this unique Box to one callback.
    let (operation, mut env) =
        *unsafe { Box::from_raw(context.cast::<(Arc<crate::async_io::HewAsyncIo>, OffloadEnv)>()) };
    // Register before racing admission. A queued job cancelled before
    // registration cannot enter C and never delays the parked owner.
    let operation = IoProducer::new(operation);
    if !operation.begin_offload(env.loan.take()) {
        return;
    }
    if let Some(detach) = crate::blocking_pool::Detach::current() {
        operation.produced_by(detach);
    }
    env.run();
    crate::blocking_pool::job_finishing();
    operation.complete(Ok(IoValue::Offload(env)));
}

#[inline]
pub(crate) fn try_submit_offload_job(
    operation: &Arc<crate::async_io::HewAsyncIo>,
    mut env: crate::async_io::offload::OffloadEnv,
) -> Option<crate::async_io::offload::OffloadEnv> {
    let borrowed = env.loan.is_some();
    let pool = if let Some(loan) = env.loan.as_mut() {
        let Some(rt) = crate::runtime::rt_current_opt() else {
            return Some(env);
        };
        if !loan.prepare_interrupt(&rt, operation) {
            operation.complete(Err(crate::async_io::IoFailure::invalid(
                "could not reserve a resource interrupt worker",
            )));
            return None;
        }
        Some(
            rt.resource_pool
                .get_or_init(crate::blocking_pool::OwnedBlockingPool::resource)
                .as_ptr(),
        )
    } else {
        crate::blocking_pool::shared_blocking_pool_opt()
    };
    let Some(pool) = pool else {
        return Some(env);
    };
    let job = Box::new((Arc::clone(operation), env));
    // SAFETY: the pool consumes the job once. Only a fully owned job may
    // detach. The resource pool joins its jobs even during shutdown.
    let submitted = unsafe {
        if borrowed {
            crate::blocking_pool::submit_waiting_joined(pool, run_offload_job, job)
        } else {
            crate::blocking_pool::submit_abandonable_owned(pool, run_offload_job, job)
        }
    };
    if let Err(job) = submitted {
        drop(job);
        operation.complete(Err(crate::async_io::IoFailure::invalid(
            "offload blocking pool could not accept work",
        )));
    }
    None
}

#[inline]
pub(crate) unsafe fn start_async_sink_finish(
    sink_ref: &crate::stream::HewSink,
    operation: &Arc<crate::async_io::HewAsyncIo>,
    waker: *const HewWaker,
) -> bool {
    // SAFETY: the sink retains its channel core until it finishes below.
    let channel = unsafe { crate::stream::clone_sink_channel_core(sink_ref) };
    // SAFETY: caller's loan survives mandatory finish drain.
    let Some(pending) = (unsafe { sink_ref.begin_finish() }) else {
        return false;
    };
    if !pending.needs_close() {
        pending.finish();
        operation.complete(Ok(crate::async_io::IoValue::Count(0)));
        return true;
    }
    if let Some(core) = channel {
        pending.finish();
        core.settle(operation);
        return true;
    }
    // SAFETY: the pending backing pins its exact adapter allocation.
    let owner = (!pending.adapter().is_null())
        .then(|| unsafe { crate::stream::sender::retain_adapter(pending.adapter()) });
    // SAFETY: the borrowed descriptor is retained until native finish cleanup completes.
    let waker = Arc::new(unsafe { crate::wake::OwnedWaker::retain(&*waker) });
    if let Some(owner) = &owner {
        owner.observe(&waker);
    }
    *operation.native.sink_finish.lock() =
        Some(crate::async_io::sink::Finish::new(pending, owner, waker));
    true
}

#[inline]
pub(crate) unsafe fn async_sink_cleanup_fault_message(
    operation: *const crate::async_io::HewAsyncIo,
) -> Option<String> {
    // SAFETY: forwarded from caller contract.
    unsafe { crate::async_io::failure_message(operation) }
}

#[inline]
pub(crate) unsafe fn start_stdin_read_line(
    waker: *const HewWaker,
) -> *const crate::async_io::HewAsyncIo {
    // SAFETY: forwarded from caller contract.
    unsafe { crate::async_io::stdin::start_native_read_line(waker) }
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct HostRuntimeLease(*mut crate::runtime_handle::HewRuntime);

impl HostRuntimeLease {
    pub(crate) const NULL: Self = Self(std::ptr::null_mut());

    #[inline]
    pub(crate) fn from_raw(runtime: *mut crate::runtime_handle::HewRuntime) -> Self {
        Self(runtime)
    }

    /// # Safety
    /// Caller owns the final retained reference transferred into this lease.
    #[inline]
    pub(crate) unsafe fn release(self) {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::runtime_handle::hew_runtime_release(self.0) };
    }
}

// SAFETY: only released on teardown after exclusive call ownership finishes.
unsafe impl Send for HostRuntimeLease {}

#[inline]
pub(crate) unsafe fn unregister_actor_names(actor_id: u64) {
    if let Some(hooks) = node_hooks::get() {
        // SAFETY: forwarded from caller contract.
        unsafe { (hooks.unregister)(actor_id) };
    }
}

impl StreamAsyncIo {
    /// # Safety
    /// Caller owns a live exclusive write operation reference.
    #[inline]
    pub(crate) unsafe fn poll_write(&self) -> i32 {
        // SAFETY: forwarded from caller contract.
        match unsafe { crate::async_io::request_status(self.0) } {
            0 => 0,
            1 => 1,
            // SAFETY: status answered Error for this live request.
            _ => match unsafe { crate::async_io::write_failure(self.0) } {
                crate::async_io::WriteFailure::Closed => 2,
                crate::async_io::WriteFailure::TimedOut(_) => 4,
                crate::async_io::WriteFailure::Other => 3,
            },
        }
    }

    /// # Safety
    /// Caller owns a live exclusive write operation whose last poll reported timeout.
    #[inline]
    pub(crate) unsafe fn timed_out_committed(&self, committed_offset: isize) -> i64 {
        // SAFETY: forwarded from caller contract.
        match unsafe { crate::async_io::write_failure(self.0) } {
            crate::async_io::WriteFailure::TimedOut(committed) => committed
                .saturating_add(i64::try_from(committed_offset).unwrap_or(0))
                .max(0),
            _ => 0,
        }
    }
}

pub(crate) struct StreamImmediate {
    status: i32,
    fault: *mut crate::fault::HewFault,
    release: *mut crate::release_walker::HewReleaseCursor,
}

// SAFETY: only accessed under `HewNativeStream`'s exclusive poll/cleanup/drop contract.
unsafe impl Send for StreamImmediate {}
// SAFETY: concurrent observers only access `HewNativeStream`'s immutable wake header.
unsafe impl Sync for StreamImmediate {}

impl StreamImmediate {
    #[inline]
    pub(crate) fn status(&self) -> i32 {
        self.status
    }

    #[inline]
    pub(crate) fn take_fault(&mut self) -> *mut crate::fault::HewFault {
        std::mem::replace(&mut self.fault, std::ptr::null_mut())
    }

    /// # Safety
    /// `visitor` must be valid per [`crate::release_walker::visit_cursor`].
    #[inline]
    pub(crate) unsafe fn visit_release(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: forwarded from caller contract.
        unsafe { crate::release_walker::visit_cursor(self.release, visitor, true) }
    }

    /// # Safety
    /// Operation must already be quiescent before releasing immediate fault and cursor.
    #[inline]
    pub(crate) unsafe fn release_begin(&mut self) -> *mut crate::release_walker::HewReleaseCursor {
        // SAFETY: an unobserved terminal fault remains owned by this operation.
        unsafe {
            crate::fault::hew_fault_drop(std::mem::replace(&mut self.fault, std::ptr::null_mut()));
        }
        std::mem::replace(&mut self.release, std::ptr::null_mut())
    }
}

/// A connection item is its handle's slot image.
fn connection_layout(layout: &HewValueLayout) {
    if !matches!(layout.size, 4 | 8) {
        crate::channel_common::abort_elem_witness(
            "native incoming stream",
            "an accepted connection needs a handle-sized witness",
        );
    }
}

/// A readiness item is `()`.
fn unit_layout(layout: &HewValueLayout) {
    if layout.size != 0 || layout.ownership_kind != HewTypeOwnershipKind::Plain {
        crate::channel_common::abort_elem_witness(
            "native readiness stream",
            "a readiness item is `()`",
        );
    }
}

/// # Safety
/// `stream` must be an exclusively borrowed [`crate::stream::HewStream`],
/// `parent` null or live for construction, and `waker` a live borrowed descriptor.
pub(crate) unsafe fn start_stream_read(
    stream: *mut crate::stream::HewStream,
    layout: HewValueLayout,
    parent: *mut crate::coro_state::HewCoroState,
    waker: *const HewWaker,
) -> (StreamAsyncIo, StreamIoFields) {
    let mut yields = ReadYield::Content;
    // SAFETY: the exclusive stream loan remains live during inspection;
    // generated cleanup retains it through producer quiescence.
    let io = unsafe {
        match (*stream).native_read() {
            Some(crate::stream::NativeRead::Content(handle)) => {
                content_layout(&layout);
                crate::async_io::start_tcp_stream_read(
                    handle,
                    waker,
                    crate::owned_value_budget::materialize::invocation_owner(parent),
                )
            }
            Some(crate::stream::NativeRead::Accept(listener)) => {
                connection_layout(&layout);
                yields = ReadYield::Connection;
                crate::async_io::hew_async_tcp_accept(listener, waker)
            }
            Some(crate::stream::NativeRead::Readiness(handle)) => {
                unit_layout(&layout);
                yields = ReadYield::Readiness;
                crate::async_io::start_readiness_watch(handle, waker)
            }
            #[cfg(unix)]
            Some(crate::stream::NativeRead::WatchedFile(handle)) => {
                content_layout(&layout);
                crate::async_io::start_watched_stream_read(
                    handle,
                    stream,
                    waker,
                    crate::owned_value_budget::materialize::invocation_owner(parent),
                )
            }
            None => {
                content_layout(&layout);
                crate::async_io::start_stream_read(
                    stream,
                    waker,
                    crate::owned_value_budget::materialize::invocation_owner(parent),
                )
            }
        }
    };
    (
        StreamAsyncIo(io),
        StreamIoFields {
            yields,
            ..StreamIoFields::EMPTY
        },
    )
}

pub(crate) unsafe fn try_nonblocking_stream_write(
    sink: *mut crate::stream::HewSink,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> Result<(StreamImmediate, StreamIoFields), i32> {
    let release = std::ptr::null_mut();
    let mut fault = std::ptr::null_mut();
    content_layout(&layout);
    // SAFETY: data still holds an initialized value matching the checked content descriptor.
    let bytes = unsafe {
        crate::channel_common::encode_elem_envelope(data, &layout, "native content try write")
    };
    // SAFETY: the optional parent invocation stays live until this constructor returns.
    let owner = unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) };
    let content = crate::async_io::content::Content::new(bytes, owner.clone())?;
    let view = crate::async_io::content::ContentView::new(&content);
    if let Some(owner) = &owner {
        // SAFETY: the source still owns its typed backing; the replacement content is already reserved.
        unsafe { owner.release_value(&layout, data) }?;
    }
    // SAFETY: the typed source is initialized; its charge was released before this physical destruction.
    crate::owned_value_budget::with_value_owner(&None, || unsafe {
        layout.drop_fn.expect("validated content destructor")(data);
    });
    let status = if sink.is_null() {
        2
    } else {
        let item = hew_cabi::sink::PendingBytes::retained(content);
        // SAFETY: the sender gate retains this live sink, and with it the pipe
        // it writes, through the synchronous capacity attempt.
        unsafe {
            match (*sink)
                .channel_core_ptr()
                .cast::<crate::channel_core::ChannelCore>()
                .as_ref()
            {
                Some(core) => core.try_send(item.to_vec()),
                None => (*sink).try_write_owned(item),
            }
        }
        .into_abi_code()
    };
    if status == 3 {
        fault = crate::stream::hew_stream_take_error_fault();
    }
    let status = match status {
        0 => 1,
        1 => 2,
        2 => 4,
        3 => 3,
        _ => std::process::abort(),
    };
    Ok((
        StreamImmediate {
            status,
            fault,
            release,
        },
        StreamIoFields {
            content: Some(view),
            ..StreamIoFields::EMPTY
        },
    ))
}

const DIRECT_WRITE_LIMIT: usize = 64 * 1024;

pub(crate) unsafe fn try_direct_tcp_write(
    sink: *mut crate::stream::HewSink,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
) -> bool {
    // SAFETY: caller exclusively borrows `sink`; clears any prior probe state first.
    let Some(connection) = (unsafe { (*sink).begin_direct_tcp_write() }) else {
        return false;
    };
    if layout.ownership_kind != HewTypeOwnershipKind::Bytes {
        return false;
    }
    // SAFETY: optional `parent` stays live; heap-limited actors always take the ordinary path.
    if unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) }.is_some() {
        return false;
    }
    content_layout(&layout);
    // SAFETY: `data` is an initialized `BytesTriple` slot matching `layout`.
    let triple = unsafe { &mut *data.cast::<crate::bytes::BytesTriple>() };
    let len = triple.len as usize;
    if len > DIRECT_WRITE_LIMIT || (len > 0 && triple.ptr.is_null()) {
        return false;
    }
    let cap = crate::request_deadline::RequestDeadline::io_cap();
    // SAFETY: optional `parent` stays live across this call.
    let cap =
        unsafe { parent.as_ref() }.map_or(cap, |s| cap.earlier(s.execution().io_deadline.get()));
    if cap.expired() || crate::turn_poll::cancellation_is_pending() {
        return false;
    }
    let Some(slot) = crate::reactor::lookup(connection).filter(|s| {
        !s.is_closed()
            && !s.has_waiter(crate::reactor::Direction::Write)
            && s.ensure_nonblocking().is_ok()
    }) else {
        return false;
    };
    let Some(channel) = slot.bytes().filter(|ch| ch.is_tcp()) else {
        return false;
    };
    if len > 0 {
        // SAFETY: valid `BytesTriple` active slice `[offset, offset + len)`.
        let slice =
            unsafe { std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), len) };
        let written = loop {
            let err = match channel.write(slice) {
                Ok(0) => {
                    std::io::Error::new(std::io::ErrorKind::WriteZero, "socket accepted no bytes")
                }
                Ok(count) => {
                    crate::transport::count_written(count);
                    break count;
                }
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => return false,
                Err(e) => e,
            };
            // SAFETY: caller exclusively borrows `sink`.
            unsafe { (*sink).record_direct_write(0, Some(err)) };
            return false;
        };
        if written < len {
            #[expect(clippy::cast_possible_truncation, reason = "written < len <= 64 KiB")]
            let adv = written as u32;
            triple.offset += adv;
            triple.len -= adv;
            // SAFETY: caller exclusively borrows `sink`.
            unsafe { (*sink).record_direct_write(written, None) };
            return false;
        }
    }
    // SAFETY: unbounded caller (`invocation_owner` is `None`); drop owned value once.
    unsafe { layout.drop_fn.expect("validated content destructor")(data) };
    true
}

pub(crate) unsafe fn try_start_sink_reactor_write(
    sink: *mut crate::stream::HewSink,
    waker: *const HewWaker,
    data: *mut c_void,
    layout: HewValueLayout,
    parent: *const crate::coro_state::HewCoroState,
    direct: hew_cabi::sink::DirectWriteAttempt,
) -> Option<Result<(StreamAsyncIo, StreamIoFields), i32>> {
    // SAFETY: the sender gate retains the exclusive endpoint loan.
    if unsafe { (*sink).is_closed() || !(*sink).channel_core_ptr().is_null() } {
        return None;
    }
    Some((|| {
        content_layout(&layout);
        if let Some(error) = direct.error {
            // SAFETY: direct probe ran only for unbounded callers; consume `data` once.
            unsafe { layout.drop_fn.expect("validated content destructor")(data) };
            // SAFETY: caller retains `sink` and lends a live `waker` descriptor.
            let io = unsafe {
                let conn = (*sink).native_connection().unwrap_or(-1);
                crate::async_io::start_failed_tcp_write(conn, &error, waker)
            };
            return Ok((StreamAsyncIo(io), StreamIoFields::EMPTY));
        }
        // Inspect both sources before changing either; quota refusal preserves them.
        // SAFETY: the sender gate retains the live sink and serializes pending-content access.
        let mut bytes = unsafe { (*sink).pending_content() };
        let committed_offset = if direct.prefix > 0 {
            isize::try_from(direct.prefix).unwrap_or(isize::MAX)
        } else {
            -isize::try_from(bytes.len()).unwrap_or(isize::MAX)
        };
        // SAFETY: data still holds an initialized value matching the checked content descriptor.
        let envelope = unsafe {
            crate::channel_common::encode_elem_envelope(data, &layout, "native content write")
        };
        bytes.extend_from_slice(&envelope);
        let value_owner =
            // SAFETY: the optional parent invocation stays live until this constructor returns.
            unsafe { crate::owned_value_budget::materialize::invocation_owner(parent) };
        let content = crate::async_io::content::Content::new(bytes, value_owner.clone())?;
        let content_view = crate::async_io::content::ContentView::new(&content);
        if let Some(owner) = &value_owner {
            // SAFETY: content owns the replacement allocation; the source still retains its typed graph.
            unsafe { owner.release_value(&layout, data) }?;
        }
        // SAFETY: the admitted buffer now owns all content and the source is consumed once.
        crate::owned_value_budget::with_value_owner(&None, || unsafe {
            layout.drop_fn.expect("validated content destructor")(data);
        });
        // SAFETY: the sender gate retains the live sink and serializes pending-content access.
        drop(unsafe { (*sink).take_pending() });
        // SAFETY: the sender gate retains the live sink and serializes pending-content access.
        let io = if let Some(connection) = unsafe { (*sink).native_connection() } {
            // SAFETY: the operation retains the endpoint loan and borrowed waker until producer quiescence.
            unsafe { crate::async_io::start_tcp_stream_write(connection, content, waker) }
        } else {
            // SAFETY: the operation retains the endpoint loan and borrowed waker until producer quiescence.
            unsafe { crate::async_io::start_sink_write(sink, content, waker) }
        };
        Ok((
            StreamAsyncIo(io),
            StreamIoFields {
                committed_offset,
                content: Some(content_view),
                ..StreamIoFields::EMPTY
            },
        ))
    })())
}

#[inline]
pub(crate) fn missing_stream_pipe_backing(_operation: &str) -> ! {
    std::process::abort()
}
