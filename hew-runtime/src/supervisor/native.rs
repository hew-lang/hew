//! Resumable declared-child invocation and private initial construction.
#[allow(
    clippy::wildcard_imports,
    reason = "supervision shares one private contract"
)]
use super::*;
use crate::coro_state::{self, CoroStatus, HewCoroState};
use crate::fault::HewFault;
use crate::lifetime::local_handles::{self, HewLocalPidId};
use crate::wake::{HewWaker, OwnedWaker};

/// Restore the previous thread carrier even when a fixture callback unwinds.
struct RestoreExecutionContext(*mut crate::execution_context::HewExecutionContext);

impl Drop for RestoreExecutionContext {
    fn drop(&mut self) {
        let _ = crate::execution_context::set_current_context(self.0);
    }
}

/// Stable storage owned by the initial operation or pending restart transaction.
/// No callback or waker owns a pointer into this allocation.
#[derive(Debug)]
pub(super) struct NativeInvocation {
    callback: HewNativeChildSpawnFn,
    owner: HewLocalPidId,
    config: *const c_void,
    result: HewLocalPidId,
    fault: *mut HewFault,
    state: *mut HewCoroState,
    frame: *mut c_void,
    started: bool,
    control: Arc<local_handles::SupervisorControl>,
    /// Where cancellation finds this invocation.
    registration: Registration,
    /// The child's first turn, held until its supervisor adopts it.
    hold: Arc<actor::AdoptionHold>,
}

/// What a [`NativeInvocation`] starts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Starts {
    Actor,
    Supervisor,
    /// A set member, beside the serialized constructions.
    Member,
}

/// Initial construction and restarts run one invocation at a time, in the
/// control's single slot. A set member's start runs its `init` beside them,
/// registered by number.
#[derive(Debug, Clone, Copy)]
enum Registration {
    Serialized,
    Member(u64),
}

impl NativeInvocation {
    /// The supervisor retains config until this invocation has been drained.
    /// The child the callback constructs takes its first turn only once
    /// [`Self::release_member`] runs.
    #[expect(
        clippy::unnecessary_box_returns,
        reason = "callback output pointers must retain this allocation's address across suspension"
    )]
    pub(super) unsafe fn new(
        sup: *mut HewSupervisor,
        callback: HewNativeChildSpawnFn,
        config: *const c_void,
        waker: &OwnedWaker,
        caller: *mut crate::cancel_token::HewCancellationToken,
        starts: Starts,
    ) -> Box<Self> {
        // SAFETY: The caller retains the supervisor/config; this owner creates its independent state and stable output storage.
        unsafe {
            // SAFETY: the owner retains the supervisor throughout construction.
            let owner = (*sup).local_pid_id;
            let control = local_handles::current_supervisor_control_for_raw(owner, sup)
                .expect("a live supervisor has its control");
            // A construction is cancelled with the code that waits for it, or
            // on its own. SAFETY: the descriptor remains retained by the
            // state, and the caller retains its optional token.
            let state = coro_state::hew_coro_state_new(waker.descriptor(), caller);
            // SAFETY: this invocation owns the live state until final cleanup.
            let cancellation = coro_state::RetainedCancellation::new(&*state);
            let registration = if starts == Starts::Member {
                Registration::Member(control.register_member_start(cancellation))
            } else {
                let mut slot = control.construction();
                assert!(
                    slot.is_none(),
                    "one serialized child invocation per supervisor"
                );
                *slot = Some(cancellation);
                Registration::Serialized
            };
            // Cancellation publishes its bit before consulting the registrations.
            // SAFETY: the owner keeps the supervisor live through registration.
            if (*sup).cancelled.load(Ordering::Acquire) {
                Self::cancel_registered(&control, registration, crate::fault::HEW_FAULT_CANCELLED);
            }
            let hold = Arc::new(actor::AdoptionHold::new(starts == Starts::Supervisor));
            (*state).execution_mut().await_adoption(Arc::clone(&hold));
            Box::new(Self {
                hold,
                registration,
                callback,
                owner,
                config,
                result: HewLocalPidId::INVALID,
                fault: ptr::null_mut(),
                state,
                frame: ptr::null_mut(),
                started: false,
                control,
            })
        }
    }

    fn cancel_registered(
        control: &local_handles::SupervisorControl,
        registration: Registration,
        reason: i32,
    ) {
        match registration {
            Registration::Serialized => control.cancel_serialized(reason),
            Registration::Member(id) => control.cancel_member_start(id, reason),
        }
    }

    /// Cancel this invocation alone.
    pub(super) fn cancel(&self, reason: i32) {
        Self::cancel_registered(&self.control, self.registration, reason);
    }

    /// Enable the constructed child's first turn: its supervisor has
    /// adopted it, or refused it and is about to stop it.
    pub(super) fn release_member(&self) {
        self.hold.release();
    }

    /// Resume only after readiness; the caller serializes every poll and keeps
    /// this boxed allocation stable until final suspension and frame destruction.
    pub(super) unsafe fn poll(
        &mut self,
        through: Option<&crate::turn_poll::ParkThrough>,
    ) -> Option<Result<HewLocalPidId, *mut HewFault>> {
        // SAFETY: This execution owner serializes the live invocation frame, state, result and fault slots through final cleanup.
        unsafe {
            // Each resume may run on another worker or the teardown owner.
            // The invocation facts stay explicit; no actor pointer is
            // borrowed from the supervisor turn across suspension.
            let execution = (*self.state).execution();
            let previous = crate::execution_context::current_context();
            let mut context = crate::execution_context::HewExecutionContext {
                cancel_token: coro_state::hew_coro_state_token(self.state),
                caller: execution.actor_caller,
                request_deadline: execution.request_deadline,
                prev_context: previous,
                ..crate::execution_context::HewExecutionContext::default()
            };
            let owner = execution.actor_turn;
            let _restore = RestoreExecutionContext(previous);
            let _adopting = self.hold.enter();
            let _ = crate::execution_context::set_current_context(&raw mut context);
            crate::fault::with_owning_actor(owner, || {
                let mut run = || {
                    if self.started {
                        crate::cont::hew_cont_resume(self.frame);
                    } else {
                        self.started = true;
                        // The child body consumes an owned owner reference.
                        self.frame = (self.callback)(
                            local_handles::hew_actor_handle_retain(self.owner),
                            self.config,
                            &raw mut self.result,
                            &raw mut self.fault,
                            self.state,
                        );
                    }
                };
                match through {
                    Some(through) => through.call(run),
                    None => run(),
                }
                let status = coro_state::hew_coro_state_status(self.state);
                if status == CoroStatus::Pending as i32 {
                    if self.frame.is_null() || crate::cont::hew_cont_done(self.frame) {
                        std::process::abort();
                    }
                    // The body may be waiting on an actor it spawned for the
                    // child's arguments, or on a supervisor it started. The
                    // child itself is published last.
                    self.release_member();
                    return None;
                }
                if status == CoroStatus::Yielded as i32 {
                    std::process::abort();
                }
                if !self.frame.is_null() {
                    if !crate::cont::hew_cont_done(self.frame) {
                        std::process::abort();
                    }
                    crate::cont::hew_cont_destroy(self.frame);
                    self.frame = ptr::null_mut();
                }
                let private = coro_state::hew_coro_state_private_status(self.state);
                match self.registration {
                    Registration::Serialized => drop(self.control.construction().take()),
                    Registration::Member(id) => self.control.finish_member_start(id),
                }
                coro_state::hew_coro_state_free(self.state);
                self.state = ptr::null_mut();
                if private == 0 && self.result != HewLocalPidId::INVALID {
                    Some(Ok(self.result))
                } else {
                    if self.fault.is_null() {
                        self.fault = crate::fault::hew_fault_new(if private == 0 {
                            crate::internal::types::HewError::ErrOom as i32
                        } else {
                            private
                        });
                    }
                    Some(Err(std::mem::replace(&mut self.fault, ptr::null_mut())))
                }
            })
        }
    }
}

impl Drop for NativeInvocation {
    fn drop(&mut self) {
        // A live frame borrows the parent config: its owner must cancel and
        // drain it, or retain the entire parent on bounded shutdown failure.
        if !self.state.is_null() {
            std::process::abort();
        }
        if !self.fault.is_null() {
            // SAFETY: an untransferred diagnostic is exclusively owned here.
            unsafe { crate::fault::hew_fault_drop(self.fault) };
        }
        local_handles::hew_actor_handle_release(self.result);
    }
}

/// Discard a completed child whose publication lost to cancellation. Its
/// canonical terminal owner remains joined to the parent until cleanup ends.
pub(super) unsafe fn discard_native_result(
    sup: *mut HewSupervisor,
    kind: c_int,
    slot: usize,
    token: HewLocalPidId,
) {
    // SAFETY: The invocation transfers one unpublished result into the existing terminal owner joined to its retained parent.
    unsafe {
        if kind == ROLE_KIND_SUPERVISOR {
            retain_nested_completion(sup, token);
            stop_local_supervisor(token);
        } else if let Some(pin) = crate::lifetime::live_actors::pin_actor(token) {
            // The unadopted actor stays runtime-owned: the runtime frees it
            // once the stop below finishes its terminal cleanup.
            if let Some(completion) = pin.actor().native_completion().cloned() {
                retain_child_completion(sup, completion);
            }
            // Its stop is bounded by its declaration's `stop:` clause.
            // SAFETY: the pin keeps the actor live across the stop request.
            child_stop::stop_detached(pin.as_ptr(), child_stop_ns(sup, slot));
        }
    }
}

/// Initial construction remains private until every declaration is installed.
/// Rollback transfers the parent to canonical teardown, then waits for its
/// completion before releasing this operation's fault/result storage.
#[derive(Debug)]
pub struct HewSupervisorConstruction {
    supervisor: *mut HewSupervisor,
    children: Vec<HewNativeChildSpec>,
    order: Vec<(usize, usize)>,
    next: usize,
    invocation: Option<Box<NativeInvocation>>,
    rollback: Option<Arc<crate::actor_native::NativeActorCompletion>>,
    waker: Arc<OwnedWaker>,
    result: HewLocalPidId,
    fault: *mut HewFault,
    final_state: bool,
    taken: bool,
    code: crate::code_owner::CodeRoot,
}

impl HewSupervisorConstruction {
    /// Begin a validated singleton or initial member. Empty sets have no
    /// construction entry and therefore require no adapter.
    unsafe fn begin_next(&mut self) {
        // SAFETY: this operation retains its private owner and config
        // until the invocation reaches final suspension.
        unsafe {
            let (declaration, slot) = self.order[self.next];
            let child = &self.children[declaration];
            let config = {
                let mut roster = (*self.supervisor).roster.lock_or_recover();
                roster.initial_member = (child.role_kind == ROLE_KIND_SET
                    && child.restart_policy != RESTART_TEMPORARY)
                    .then_some(slot);
                roster.config_buf
            };
            self.invocation = Some(NativeInvocation::new(
                self.supervisor,
                child.spawn.expect("validated initial template"),
                config.cast_const(),
                &self.waker,
                caller_token(),
                if child.role_kind == ROLE_KIND_SUPERVISOR {
                    Starts::Supervisor
                } else {
                    Starts::Actor
                },
            ));
        }
    }

    unsafe fn rollback(&mut self) {
        // SAFETY: The operation uniquely owns the private parent and transfers it once to canonical teardown.
        unsafe {
            // SAFETY: this operation owns the still-private parent.
            let token = (*self.supervisor).local_pid_id;
            self.rollback = local_handles::current_supervisor_completion(token);
            if let Some(completion) = &self.rollback {
                completion.wake_on_finish(&self.waker);
            }
            // The stop request hands this allocation to the canonical teardown owner.
            hew_supervisor_stop_native(token);
            self.supervisor = ptr::null_mut();
        }
    }
}

/// Extract a non-empty supervisor type name from a caller-provided C string.
///
/// # Safety
/// When non-null, `name` must point to a valid NUL-terminated C string for
/// the duration of this call.
unsafe fn supervisor_type_name(name: *const std::ffi::c_char) -> Option<String> {
    if name.is_null() {
        return None;
    }
    // SAFETY: forwarded from this helper's contract.
    unsafe { std::ffi::CStr::from_ptr(name) }
        .to_str()
        .ok()
        .filter(|text| !text.is_empty())
        .map(str::to_owned)
}

/// The cancellation token of the code polling an initial construction: its
/// published invocation's, or else its execution context's. A child body that
/// waits on its own stack observes the caller's cancellation through it. A
/// deferred region runs on when its function is cancelled, so it has none.
pub(super) fn caller_token() -> *mut crate::cancel_token::HewCancellationToken {
    if crate::turn_poll::suppressed() {
        return ptr::null_mut();
    }
    let invocation = crate::turn_poll::published_invocation();
    if !invocation.is_null() {
        // SAFETY: the published invocation is live while its code polls.
        return unsafe { coro_state::hew_coro_state_token(invocation) };
    }
    let context = crate::execution_context::current_context();
    // SAFETY: an installed context and its token are live for this poll.
    unsafe { context.as_ref() }.map_or(ptr::null_mut(), |context| context.cancel_token)
}

/// Adopt config and copy descriptors without invoking child code.
///
/// # Safety
/// Config is uniquely transferred (including refusal), descriptors are readable
/// for `child_count`, and waker obeys its retained descriptor contract.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_spawn_new(
    strategy: c_int,
    max_restarts: i64,
    window_ns: i64,
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
    children: *const HewNativeChildSpec,
    child_count: usize,
    waker: *const HewWaker,
    code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
    name: *const std::ffi::c_char,
) -> *mut HewSupervisorConstruction {
    // SAFETY: The caller transfers config and lends readable descriptors and a retained waker; this operation owns the private parent.
    unsafe {
        if waker.is_null() || (child_count != 0 && children.is_null()) {
            super::declaration::release_unadopted_config(config, config_drop);
            return ptr::null_mut();
        }
        // A zero-child supervisor may arrive from C as `(NULL, 0)`. Rust raw
        // slices still require a non-null aligned pointer at length zero, so
        // branch before constructing the borrowed slice.
        let waker = Arc::new(OwnedWaker::retain(&*waker));
        let children = if child_count == 0 {
            Vec::new()
        } else {
            // SAFETY: the caller retains its non-empty descriptor array during
            // this call.
            std::slice::from_raw_parts(children, child_count).to_vec()
        };
        let mut op = Box::new(HewSupervisorConstruction {
            code: crate::code_owner::CodeRoot::acquire(code_owner),
            supervisor: ptr::null_mut(),
            children,
            order: Vec::new(),
            next: 0,
            invocation: None,
            rollback: None,
            waker,
            result: HewLocalPidId::INVALID,
            fault: ptr::null_mut(),
            final_state: false,
            taken: false,
        });
        let valid_count = op.children.iter().all(HewNativeChildSpec::valid_size)
            && matches!(
                strategy,
                STRATEGY_ONE_FOR_ONE | STRATEGY_ONE_FOR_ALL | STRATEGY_REST_FOR_ONE
            );
        let valid_backoff = op.children.iter().all(HewNativeChildSpec::valid_backoff);
        let valid_intensity = max_restarts >= 0 && window_ns > 0;
        if !valid_intensity || !valid_count || !valid_backoff {
            // SAFETY: the operation still owns the unadopted config.
            declaration::release_unadopted_config(config, config_drop);
            op.fault = Box::into_raw(Box::new(HewFault::with_message(
                crate::internal::types::HEW_TRAP_USER_PANIC,
                if !valid_intensity {
                    "supervisor intensity requires a non-negative restart count and a window greater than 0ns"
                } else if valid_backoff {
                    "children count and max must be between 0 and 2147483647, with count <= max"
                } else {
                    "supervisor backoff requires positive initial and maximum >= initial, or both zero"
                }
                .into(),
            )));
            op.final_state = true;
            return Box::into_raw(op);
        }
        // Both operands passed the signed checks above.
        op.supervisor = super::lifecycle::new_supervisor(
            strategy,
            max_restarts.cast_unsigned(),
            window_ns.cast_unsigned(),
        );
        if op.supervisor.is_null() {
            declaration::release_unadopted_config(config, config_drop);
            op.fault = crate::fault::hew_fault_new(crate::internal::types::HewError::ErrOom as i32);
            op.final_state = true;
            return Box::into_raw(op);
        }
        // Only the token reaches the program, so a spent root may retire itself.
        (*op.supervisor).token_owned = true;
        (*op.supervisor).type_name = supervisor_type_name(name);
        let mut declarations: Vec<_> = op.children.iter().enumerate().collect();
        declarations.sort_unstable_by_key(|(_, child)| child.startup_rank);
        let valid_order = declarations
            .iter()
            .enumerate()
            .all(|(rank, (_, child))| child.startup_rank as usize == rank);
        let slots = {
            // SAFETY: the operation exclusively owns this fresh parent.
            let mut roster = (*op.supervisor).roster.lock_or_recover();
            roster.config_buf = config;
            roster.config_drop_fn = config_drop;
            roster.native_code = Some(op.code.clone());
            if valid_order {
                declaration::register_native_roster(
                    &(*op.supervisor).book,
                    &mut roster,
                    &op.children,
                )
            } else {
                None
            }
        };
        if let Some(slots) = slots {
            op.order = declarations
                .iter()
                .flat_map(|(declaration, _)| {
                    slots[*declaration].iter().map(|slot| (*declaration, *slot))
                })
                .collect();
            // Private construction admits earlier sibling roles, while lifecycle
            // notifications wait for publication or rollback.
            (*op.supervisor).constructing.store(true, Ordering::Release);
        } else {
            op.fault = crate::fault::hew_fault_new(crate::internal::types::HewError::ErrOom as i32);
            op.rollback();
        }
        Box::into_raw(op)
    }
}

/// Advance initial construction; cancellation drains the active callback and
/// canonical rollback before final completion. `cancellation` is zero while
/// running, otherwise the caller's ordinary cancellation fault code.
///
/// # Safety
/// The caller exclusively owns a live operation until take/free.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_spawn_poll(
    op: *mut HewSupervisorConstruction,
    cancellation: c_int,
) -> c_int {
    cabi_guard!(op.is_null(), 1);
    // A child body that waits parks the caller's turn through this call:
    // the operation holds no lock or thread state across its callback.
    let through = &crate::turn_poll::ParkThrough::open();
    // SAFETY: The caller exclusively owns this live operation, its retained parent and boxed invocation through final rollback.
    unsafe {
        let op = &mut *op;
        if op.final_state {
            return 1;
        }
        if let Some(completion) = &op.rollback {
            op.final_state = completion.is_finished();
            return c_int::from(op.final_state);
        }
        // SAFETY: the operation retains its private parent until rollback transfer.
        let cancellation = match cancellation {
            0 if (*op.supervisor).cancelled.load(Ordering::Acquire) => {
                crate::fault::HEW_FAULT_CANCELLED
            }
            code => code,
        };
        let cancelled = cancellation != 0;
        if cancelled && op.fault.is_null() {
            op.fault = crate::fault::hew_fault_from_cancellation(ptr::null(), cancellation);
        }
        loop {
            if op.invocation.is_none() {
                if cancelled || op.next == op.order.len() {
                    break;
                }
                op.begin_next();
            }
            let invocation = op
                .invocation
                .as_mut()
                .unwrap_or_else(|| std::process::abort());
            if cancelled {
                invocation.cancel(cancellation);
            }
            let Some(outcome) = invocation.poll(Some(through)) else {
                return 0;
            };
            (*op.supervisor).roster.lock_or_recover().initial_member = None;
            // Keep the callback's owned result until adoption or discard has
            // consumed its identity. The live actor owns its route separately.
            let invocation = op
                .invocation
                .take()
                .unwrap_or_else(|| std::process::abort());
            let (declaration, slot) = op.order[op.next];
            let cancelled = cancelled || (*op.supervisor).cancelled.load(Ordering::Acquire);
            match outcome {
                Ok(token) => {
                    let kind = op.children[declaration].kind();
                    let adopted = !cancelled
                        && declaration::adopt_native_child(op.supervisor, slot, kind, token);
                    invocation.release_member();
                    if !adopted {
                        discard_native_result(op.supervisor, kind, slot, token);
                        if op.fault.is_null() {
                            op.fault = crate::fault::hew_fault_new(
                                if cancelled || (*op.supervisor).cancelled.load(Ordering::Acquire) {
                                    crate::fault::HEW_FAULT_CANCELLED
                                } else {
                                    crate::internal::types::HewError::ErrOom as i32
                                },
                            );
                        }
                        break;
                    }
                    op.next += 1;
                }
                Err(fault) => {
                    if op.fault.is_null() {
                        op.fault = fault;
                    } else {
                        crate::fault::hew_fault_drop(fault);
                    }
                    break;
                }
            }
        }
        if op.fault.is_null() && hew_supervisor_start(op.supervisor) == 0 {
            // The result is the program's first handle value.
            op.result = local_handles::hew_actor_handle_retain((*op.supervisor).local_pid_id);
            op.supervisor = ptr::null_mut();
            op.final_state = true;
            return 1;
        }
        if op.fault.is_null() {
            op.fault = crate::fault::hew_fault_new(
                if (*op.supervisor).cancelled.load(Ordering::Acquire) {
                    crate::fault::HEW_FAULT_CANCELLED
                } else {
                    crate::internal::types::HewError::ErrOom as i32
                },
            );
        }
        op.rollback();
        op.final_state = op
            .rollback
            .as_ref()
            .is_none_or(|completion| completion.is_finished());
        c_int::from(op.final_state)
    }
}

/// Transfer the final result or diagnostic exactly once.
///
/// # Safety
/// `op` is final, untaken, and fault points to a writable empty slot.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_spawn_take(
    op: *mut HewSupervisorConstruction,
    fault: *mut *mut HewFault,
) -> HewLocalPidId {
    if op.is_null() {
        if !fault.is_null() {
            // SAFETY: caller supplied a non-null out-slot.
            unsafe { *fault = ptr::null_mut() };
        }
        return HewLocalPidId::INVALID;
    }
    // SAFETY: The caller owns the final operation and lends its empty output fault slot for this one transfer.
    unsafe {
        let op = &mut *op;
        if !op.final_state || op.taken {
            eprintln!(
                "fatal: hew_supervisor_native_spawn_take called out of lifecycle order (final={}, taken={})",
                op.final_state, op.taken
            );
            std::process::abort();
        }
        op.taken = true;
        let op_fault = std::mem::replace(&mut op.fault, ptr::null_mut());
        let result = std::mem::replace(&mut op.result, HewLocalPidId::INVALID);
        if fault.is_null() {
            if !op_fault.is_null() {
                crate::fault::hew_fault_drop(op_fault);
            }
            if result != HewLocalPidId::INVALID {
                super::lifecycle::stop_local_supervisor(result);
                local_handles::hew_actor_handle_release(result);
            }
            return HewLocalPidId::INVALID;
        }
        crate::fault::hew_fault_rethrow_construction(op_fault);
        *fault = op_fault;
        result
    }
}

/// Release a final operation after result transfer.
///
/// # Safety
/// `op` is final, taken, and exclusively owned.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_native_spawn_free(op: *mut HewSupervisorConstruction) {
    cabi_guard!(op.is_null());
    // SAFETY: The caller transfers the final, taken operation exactly once.
    unsafe {
        let op = Box::from_raw(op);
        if !op.final_state || !op.taken {
            eprintln!(
                "fatal: hew_supervisor_native_spawn_free called out of lifecycle order (final={}, taken={})",
                op.final_state, op.taken
            );
            std::process::abort();
        }
    }
}

/// The exact declaration generation checked again when an invocation finishes.
enum NativePublication {
    Actor {
        index: usize,
        identity: u64,
        _replay: Option<Arc<member::MemberConfig>>,
    },
    Supervisor {
        index: usize,
        identity: u64,
        previous: *mut HewSupervisor,
        previous_token: HewLocalPidId,
    },
}

impl NativePublication {
    fn kind(&self) -> c_int {
        match self {
            Self::Actor { .. } => ROLE_KIND_ACTOR,
            Self::Supervisor { .. } => ROLE_KIND_SUPERVISOR,
        }
    }

    fn index(&self) -> usize {
        match self {
            Self::Actor { index, .. } | Self::Supervisor { index, .. } => *index,
        }
    }

    /// Whether `role` is an actor role whose spec is spent.
    unsafe fn spent_actor(sup: *mut HewSupervisor, role: RestartChildRole) -> bool {
        let RestartChildRole::Actor(identity) = role else {
            return false;
        };
        // SAFETY: the caller retains the supervisor.
        let roster = unsafe { &(*sup).roster }.lock_or_recover();
        roster
            .child_specs
            .iter()
            .any(|spec| spec.identity == identity && spec.spent)
    }

    /// Read the callback and exact-generation publication facts together.
    unsafe fn snapshot(
        sup: *mut HewSupervisor,
        role: RestartChildRole,
    ) -> Option<(Self, HewNativeChildSpawnFn, *const c_void)> {
        // SAFETY: The caller retains the parent; the roster lock protects each declaration and borrowed config snapshot.
        unsafe {
            let roster = (*sup).roster.lock_or_recover();
            match role {
                RestartChildRole::Actor(identity) => {
                    let (index, spec) = roster
                        .child_specs
                        .iter()
                        .enumerate()
                        .find(|(_, spec)| spec.identity == identity && !spec.spent)?;
                    Some((
                        Self::Actor {
                            index,
                            identity,
                            _replay: spec.replay.clone(),
                        },
                        spec.native_spawn?,
                        spec.config.cast_const(),
                    ))
                }
                RestartChildRole::Supervisor { index, identity } => {
                    let spec = roster.child_supervisor_specs.get(index)?.as_ref()?;
                    if spec.identity != identity || spec.spent {
                        return None;
                    }
                    Some((
                        Self::Supervisor {
                            index,
                            identity,
                            previous: roster.child_supervisors[index],
                            previous_token: roster.child_supervisor_tokens[index],
                        },
                        spec.spawn,
                        spec.config,
                    ))
                }
            }
        }
    }

    unsafe fn publish(&self, sup: *mut HewSupervisor, token: HewLocalPidId) -> bool {
        // SAFETY: The invocation owns its fresh result, while the caller retains the parent through exact-generation publication.
        unsafe {
            match self {
                Self::Actor {
                    index, identity, ..
                } => {
                    let Some(pin) = crate::lifetime::live_actors::pin_actor(token) else {
                        return false;
                    };
                    let child = pin.as_ptr();
                    // The fresh actor has no supervision edge until this invocation
                    // transfers it.
                    (*child).supervisor = sup.cast();
                    #[expect(
                        clippy::cast_possible_truncation,
                        clippy::cast_possible_wrap,
                        reason = "declaration slots fit i32"
                    )]
                    {
                        (*child).supervisor_child_index = *index as i32;
                    }
                    let mut roster = (*sup).roster.lock_or_recover();
                    // A stop publishes its cancellation before it reads the roles.
                    if (*sup).cancelled.load(Ordering::Acquire)
                        || !roster
                            .child_specs
                            .get(*index)
                            .is_some_and(|spec| spec.identity == *identity && !spec.spent)
                        // Adoption is the commit point: the roster takes the
                        // allocation from the runtime, which would otherwise
                        // free it after its terminal cleanup. A child that
                        // already ended or began retiring is not published.
                        || !crate::lifetime::live_actors::adopt_supervised_child(&*child)
                    {
                        return false;
                    }
                    roster.child_specs[*index].backoff.published();
                    roster.children[*index] = child;
                    let slot = role_book::Slot::actor(u32::try_from(*index).unwrap_or(u32::MAX));
                    let effects = publish_actor(&(*sup).book, slot, child);
                    drop(roster);
                    super::role::apply_effects(sup, slot, effects);
                    true
                }
                Self::Supervisor {
                    index,
                    identity,
                    previous,
                    previous_token,
                } => {
                    let Some(pin) = local_handles::pin_current_supervisor(token) else {
                        return false;
                    };
                    let child = pin.supervisor();
                    let mut roster = (*sup).roster.lock_or_recover();
                    if (*sup).cancelled.load(Ordering::Acquire)
                        || !roster
                            .child_supervisor_specs
                            .get(*index)
                            .and_then(Option::as_ref)
                            .is_some_and(|spec| spec.identity == *identity && !spec.spent)
                        || roster.child_supervisors.get(*index) != Some(previous)
                        || roster.child_supervisor_tokens.get(*index) != Some(previous_token)
                    {
                        return false;
                    }

                    adopt_nested_edge(child, sup, *index, roster.nested_is_temporary(*index));
                    roots::hew_shutdown_unregister_supervisor(child);

                    let effects = roster.publish_nested(&(*sup).book, *index, child, token);
                    if let Some(spec) = roster.child_supervisor_specs[*index].as_mut() {
                        spec.backoff.published();
                    }
                    drop(roster);
                    super::role::apply_effects(
                        sup,
                        role_book::Slot::nested(u32::try_from(*index).unwrap_or(u32::MAX)),
                        effects,
                    );
                    true
                }
            }
        }
    }

    /// The next attempt at an actor role that failed to build waits longer.
    fn failed(&self, sup: *mut HewSupervisor) {
        let Self::Actor {
            index, identity, ..
        } = self
        else {
            return;
        };
        // SAFETY: the construction retains the supervisor.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: as above; cancellation freezes the roles.
        if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
            return;
        }
        if let Some(spec) = roster
            .child_specs
            .get_mut(*index)
            .filter(|spec| spec.identity == *identity && !spec.spent)
        {
            apply_restart_backoff(spec);
        }
    }
}

/// How a group restart's construction ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Built {
    /// Every role is published.
    Complete,
    /// The supervisor's stop, the program's end or a retired declaration
    /// refused the rest: nothing failed, and nothing more starts.
    Refused,
    /// This role's replacement faulted in its `init`: a crash of the role,
    /// which its supervisor answers like any other (spec 5.5).
    Faulted(RestartChildRole),
}

/// The construction phase of the existing group restart transaction. The
/// stopped wave and fault records remain owned by `PendingGroupRestart`.
pub(super) struct NativeReconstruction {
    roles: Vec<RestartChildRole>,
    next: usize,
    invocation: Option<(NativePublication, Box<NativeInvocation>)>,
    _code: Option<crate::code_owner::CodeRoot>,
    /// Marked rebuilding while this construction lives.
    control: Arc<local_handles::SupervisorControl>,
    /// The program's end epoch when this construction began, read after the
    /// control was marked: an end that the cut finds unmarked arrived first.
    began: u64,
}

impl Drop for NativeReconstruction {
    fn drop(&mut self) {
        self.control.set_rebuilding(false);
    }
}

impl NativeReconstruction {
    /// Whether a shutdown request or a signal arrived after this construction
    /// began: it cancels a replacement still in its `init`, and the restart
    /// then does not complete (spec 5.3).
    pub(super) fn overtaken_by_program_end(&self) -> bool {
        crate::program_end::end_epoch() != self.began
    }

    pub(super) unsafe fn new(sup: *mut HewSupervisor, roles: &[RestartChildRole]) -> Self {
        // SAFETY: The caller retains the supervisor/config; this owner creates its independent state and stable output storage.
        unsafe {
            let roster = (*sup).roster.lock_or_recover();
            let mut roles = roles.to_vec();
            let order = roster.native_startup_order();
            roles.sort_unstable_by_key(|role| {
                order
                    .iter()
                    .position(|identity| *identity == role.identity())
                    .expect("native declaration rank")
            });
            // Keep lifecycle policy serialized throughout suspended construction,
            // as it was during a synchronous supervisor turn.
            (*sup).constructing.store(true, Ordering::Release);
            let control =
                local_handles::current_supervisor_control_for_raw((*sup).local_pid_id, sup)
                    .expect("a live supervisor has its control");
            control.set_rebuilding(true);
            Self {
                _code: roster.native_code.clone(),
                roles,
                next: 0,
                invocation: None,
                control,
                began: crate::program_end::end_epoch(),
            }
        }
    }

    /// The roles this construction has not started, in start order.
    pub(super) fn unbuilt(&self) -> &[RestartChildRole] {
        &self.roles[self.next.min(self.roles.len())..]
    }

    /// Leave the next role unbuilt: its own delayed restart brings it back.
    pub(super) fn skip(&mut self) {
        self.next += 1;
    }

    /// None retains this transaction until its ordinary readiness notification.
    pub(super) unsafe fn poll(
        &mut self,
        sup: *mut HewSupervisor,
        waker: &OwnedWaker,
    ) -> Option<Built> {
        // SAFETY: This execution owner serializes the live invocation frame, state, result and fault slots through final cleanup.
        unsafe {
            loop {
                // Every role published: a stop that began after the last
                // publication finds the group restarted.
                if self.invocation.is_none() && self.next == self.roles.len() {
                    return Some(Built::Complete);
                }
                if (*sup).cancelled.load(Ordering::Acquire)
                    || !crate::program_end::permits_restart()
                    || self.overtaken_by_program_end()
                {
                    return self.drain_cancelled(sup).then_some(Built::Refused);
                }
                if self.invocation.is_none()
                    && NativePublication::spent_actor(sup, self.roles[self.next])
                {
                    // A crash hook that answered GiveUp after the group took
                    // its role spent it: the group does not start it again.
                    self.next += 1;
                    continue;
                }
                if self.invocation.is_none() {
                    let Some((publication, callback, config)) =
                        NativePublication::snapshot(sup, self.roles[self.next])
                    else {
                        return Some(Built::Refused);
                    };
                    let starts = match publication {
                        NativePublication::Actor { .. } => Starts::Actor,
                        NativePublication::Supervisor { .. } => Starts::Supervisor,
                    };
                    self.invocation = Some((
                        publication,
                        NativeInvocation::new(
                            sup,
                            callback,
                            config,
                            waker,
                            ptr::null_mut(),
                            starts,
                        ),
                    ));
                    // An end whose cut found no invocation registered arrived
                    // before this registration, so this look sees it.
                    if self.overtaken_by_program_end() {
                        continue;
                    }
                }
                let (publication, invocation) =
                    self.invocation.as_mut().expect("active restart child");
                // While the replacement's `init` is suspended, the program's
                // end cancels its registration (spec 5.3).
                let outcome = invocation.poll(None)?;
                let overtaken = crate::program_end::end_epoch() != self.began;
                let built = match outcome {
                    Ok(token) => {
                        let published = publication.publish(sup, token);
                        invocation.release_member();
                        if published {
                            Built::Complete
                        } else {
                            discard_native_result(
                                sup,
                                publication.kind(),
                                publication.index(),
                                token,
                            );
                            Built::Refused
                        }
                    }
                    Err(fault) => {
                        // The pending group owns the original failure record. A
                        // constructor refusal cannot replace or clear its ruling.
                        crate::fault::hew_fault_drop(fault);
                        // One the program's end or the supervisor's stop
                        // cancelled did not fail.
                        if overtaken || (*sup).cancelled.load(Ordering::Acquire) {
                            Built::Refused
                        } else {
                            publication.failed(sup);
                            Built::Faulted(self.roles[self.next])
                        }
                    }
                };
                self.invocation.take();
                if built != Built::Complete {
                    return Some(built);
                }
                self.next += 1;
            }
        }
    }

    /// Teardown has drained the self actor, so it now exclusively owns the
    /// suspended invocation. Cancellation must finish typed cleanup before
    /// config or any sibling can be reclaimed.
    pub(super) unsafe fn drain_cancelled(&mut self, sup: *mut HewSupervisor) -> bool {
        // SAFETY: Self-actor quiescence transfers this frame exclusively to teardown, which retains siblings and config until it finishes.
        unsafe {
            let Some((publication, invocation)) = self.invocation.as_mut() else {
                return true;
            };
            invocation.cancel(crate::fault::HEW_FAULT_CANCELLED);
            let Some(outcome) = invocation.poll(None) else {
                return false;
            };
            match outcome {
                Ok(token) => {
                    invocation.release_member();
                    discard_native_result(sup, publication.kind(), publication.index(), token);
                }
                Err(fault) => crate::fault::hew_fault_drop(fault),
            }
            self.invocation.take();
            true
        }
    }
}

/// Test-host driver for native ABI fixtures. Production construction is always
/// polled by the generated caller or existing pending restart transaction.
#[cfg(test)]
#[expect(
    clippy::too_many_arguments,
    reason = "test host mirrors the native initial-construction ABI"
)]
pub(crate) unsafe fn native_spawn_for_test(
    strategy: c_int,
    max_restarts: i64,
    window_ns: i64,
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
    children: *const HewNativeChildSpec,
    child_count: usize,
    fault: *mut *mut HewFault,
) -> HewLocalPidId {
    // SAFETY: The fixture transfers config and retains its descriptors; this test host serializes the complete operation.
    unsafe {
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: fixtures transfer the config and retain their typed descriptors.

        let op = hew_supervisor_native_spawn_new(
            strategy,
            max_restarts,
            window_ns,
            config,
            config_drop,
            children,
            child_count,
            waker.descriptor(),
            ptr::null(),
            ptr::null(),
        );
        while hew_supervisor_native_spawn_poll(op, 0) == 0 {
            ready.wait();
        }
        let token = hew_supervisor_native_spawn_take(op, fault);
        hew_supervisor_native_spawn_free(op);
        token
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zero_child_supervisor_accepts_c_null_empty_array_without_ub() {
        let _runtime = crate::runtime_test_guard();
        let mut fault = ptr::null_mut();
        // SAFETY: this exercises the conventional C representation of an
        // empty array. The test owns the returned supervisor token and fault.
        let token = unsafe {
            native_spawn_for_test(
                STRATEGY_ONE_FOR_ONE,
                3,
                5_000_000_000,
                ptr::null_mut(),
                None,
                ptr::null(),
                0,
                &raw mut fault,
            )
        };
        assert!(fault.is_null());
        let pin = local_handles::pin_current_supervisor(token)
            .expect("zero-child supervisor should publish");
        let supervisor = pin.supervisor();
        drop(pin);
        // SAFETY: this test owns the published supervisor token.
        unsafe { hew_supervisor_stop(supervisor) };
    }

    #[test]
    fn native_spawn_preserves_full_width_restart_budgets() {
        let _runtime = crate::runtime_test_guard();
        for budget in [1_i64, 500_000_001, 5_000_000_000, i64::MAX] {
            let mut fault = ptr::null_mut();
            // SAFETY: the test passes an empty descriptor array and owns
            // the returned supervisor token and fault.
            let token = unsafe {
                native_spawn_for_test(
                    STRATEGY_ONE_FOR_ONE,
                    budget,
                    budget,
                    ptr::null_mut(),
                    None,
                    ptr::null(),
                    0,
                    &raw mut fault,
                )
            };
            assert!(fault.is_null());
            let pin = local_handles::pin_current_supervisor(token).expect("published supervisor");
            let supervisor = pin.supervisor();
            // SAFETY: the pin keeps the supervisor and its roster live.
            let sup = unsafe { &*supervisor };
            assert_eq!(sup.max_restarts, budget.cast_unsigned());
            assert_eq!(sup.window_ns, budget.cast_unsigned());
            {
                let mut roster = sup.roster.lock_or_recover();
                roster.restart_times.record(1, sup.max_restarts);
                let at_boundary = 1 + budget.cast_unsigned();
                assert_eq!(roster.restart_times.recent(at_boundary, sup.window_ns), 1);
                assert_eq!(
                    roster.restart_times.recent(at_boundary + 1, sup.window_ns),
                    0
                );
            }
            drop(pin);
            // SAFETY: the test owns the published supervisor token.
            unsafe { hew_supervisor_stop(supervisor) };
        }
    }

    #[test]
    fn a_stopped_supervisor_identity_goes_with_its_last_handle_value() {
        unsafe extern "C-unwind" fn spawn_worker(
            owner: HewLocalPidId,
            _config: *const c_void,
            result: *mut HewLocalPidId,
            _fault: *mut *mut HewFault,
            state: *mut HewCoroState,
        ) -> *mut c_void {
            // A child body consumes its owner value, as compiled bodies do.
            local_handles::hew_actor_handle_release(owner);
            // SAFETY: the invocation owns its output and completion slots; the
            // empty actor owns no state.
            unsafe {
                let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, None);
                *result = local_handles::hew_actor_handle_retain((*actor).local_pid_id);
                coro_state::hew_coro_state_finish(state, 0);
            }
            ptr::null_mut()
        }
        let _runtime = crate::runtime_test_guard();
        let child = HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind: ROLE_KIND_ACTOR,
            spawn: Some(spawn_worker),
            initial_count: 0,
            unbounded: 0,
            member_max: 0,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };
        let baseline = local_handles::current_supervisor_identity_counts_for_test();
        let role_of = |token: HewLocalPidId| {
            declaration::hew_supervisor_native_role_owner(
                local_handles::hew_actor_handle_retain(token),
                0,
                false,
            )
        };
        for _ in 0..200 {
            let mut fault = ptr::null_mut();
            // SAFETY: the descriptor is live and construction owns no config.
            let token = unsafe {
                native_spawn_for_test(
                    STRATEGY_ONE_FOR_ONE,
                    3,
                    5_000_000_000,
                    ptr::null_mut(),
                    None,
                    &raw const child,
                    1,
                    &raw mut fault,
                )
            };
            assert!(fault.is_null());
            let role = role_of(token);
            assert_ne!(role, HewLocalPidId::INVALID);
            let supervisor = local_handles::pin_current_supervisor(token)
                .expect("a constructed supervisor is live")
                .supervisor();
            // SAFETY: the program's handle value keeps this test's access; the
            // stop reclaims the allocation.
            unsafe { hew_supervisor_stop(supervisor) };
            assert!(local_handles::pin_current_supervisor(token).is_none());

            // Held values keep the stopped identities, and the role still
            // compares identical to a fresh projection of the same slot.
            let (supervisors, roles) = local_handles::current_supervisor_identity_counts_for_test();
            assert_eq!((supervisors, roles), (baseline.0 + 1, baseline.1 + 1));
            let again = role_of(token);
            assert_eq!(again, role);
            local_handles::hew_actor_handle_release(again);

            local_handles::hew_actor_handle_release(role);
            local_handles::hew_actor_handle_release(token);
            assert_eq!(
                local_handles::current_supervisor_identity_counts_for_test(),
                baseline,
                "the last handle values reclaim the stopped identities"
            );
        }
    }

    #[test]
    fn a_stopped_children_handle_borrows_its_supervisor() {
        let _runtime = crate::runtime_test_guard();
        let baseline = local_handles::current_supervisor_identity_counts_for_test();
        let mut fault = ptr::null_mut();
        // SAFETY: an empty supervisor needs no descriptors or config.
        let token = unsafe {
            native_spawn_for_test(
                STRATEGY_ONE_FOR_ONE,
                3,
                5_000_000_000,
                ptr::null_mut(),
                None,
                ptr::null(),
                0,
                &raw mut fault,
            )
        };
        assert!(fault.is_null());
        let supervisor = local_handles::pin_current_supervisor(token)
            .expect("a constructed supervisor is live")
            .supervisor();
        // SAFETY: the program's handle value keeps this test's access.
        unsafe { hew_supervisor_stop(supervisor) };
        assert_eq!(hew_supervisor_children_len(token, 0), 0);
        local_handles::hew_actor_handle_release(token);
        assert_eq!(
            local_handles::current_supervisor_identity_counts_for_test(),
            baseline,
            "the query held no reference to the stopped supervisor"
        );
    }

    struct Config {
        destroyed: Arc<AtomicUsize>,
        dropped: Arc<AtomicUsize>,
        ignore_cancellation: bool,
        cancel_on_resume: bool,
        /// Any wake of the supervisor resumes a constructor. While this is
        /// set, only a cancellation finishes one, so a test can rely on
        /// finding it pending.
        hold_until_cancelled: Arc<AtomicBool>,
        expected_cancellation: i32,
    }

    #[repr(C)]
    struct SuspendedChild {
        prefix: crate::cont::CoroFramePrefix,
        config: *const Config,
        owner: HewLocalPidId,
        wait: *mut role::HewNativeRestartWait,
        result: *mut HewLocalPidId,
        state: *mut HewCoroState,
    }

    unsafe fn assert_context(state: *mut HewCoroState) {
        // SAFETY: the callback invocation retains state and installs its carrier.
        unsafe {
            let context = crate::execution_context::current_context();
            assert!(!context.is_null());
            assert!((*context).actor.is_null());
            assert_eq!(
                (*context).cancel_token,
                coro_state::hew_coro_state_token(state)
            );
        }
    }

    unsafe extern "C-unwind" fn resume_child(frame: *mut c_void) {
        // SAFETY: The invocation exclusively resumes this fixture frame and keeps its config, state and output slot live.
        unsafe {
            // SAFETY: the invocation owns this suspended fixture frame and config.
            let frame = &mut *frame.cast::<SuspendedChild>();
            assert_context(frame.state);
            let config = &*frame.config;
            assert_eq!(config.dropped.load(Ordering::Acquire), 0);
            if config.cancel_on_resume {
                let pin = local_handles::pin_current_supervisor(frame.owner).unwrap();
                request_supervisor_shutdown(pin.supervisor());
            }
            // SAFETY: the invocation exclusively resumes its live state.
            let cancelled = coro_state::hew_coro_state_is_cancelled(frame.state) != 0;
            if !cancelled && config.hold_until_cancelled.load(Ordering::Acquire) {
                return;
            }
            let code = if cancelled {
                coro_state::hew_coro_state_cancel_code(frame.state)
            } else {
                0
            };
            if cancelled {
                assert_eq!(code, config.expected_cancellation);
            }
            let status = if cancelled && !config.ignore_cancellation {
                code
            } else {
                // A compiled constructor returns a handle to a runtime-owned
                // actor. The supervisor may discard that result on cancellation.
                let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, None);
                assert!(!actor.is_null());
                crate::lifetime::live_actors::mark_runtime_owned(&*actor);
                *frame.result = local_handles::hew_actor_handle_retain((*actor).local_pid_id);
                0
            };
            frame.prefix.resume = None;
            coro_state::hew_coro_state_finish(frame.state, status);
        }
    }

    unsafe extern "C-unwind" fn destroy_child(frame: *mut c_void) {
        // SAFETY: Final suspension transfers this unique fixture frame here; its config and role wait remain live until destruction.
        unsafe {
            // SAFETY: final suspension transferred the unique frame here.
            let frame = Box::from_raw(frame.cast::<SuspendedChild>());
            assert_context(frame.state);
            role::hew_supervisor_native_restart_wait_free(frame.wait);
            local_handles::hew_actor_handle_release(frame.owner);
            assert!(frame.prefix.resume.is_none());
            (*frame.config).destroyed.fetch_add(1, Ordering::AcqRel);
        }
    }

    unsafe extern "C-unwind" fn begin_child(
        owner: HewLocalPidId,
        config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        // SAFETY: The invocation retains config/output/state; the returned fixture frame owns its ordinary restart-wait registration.
        unsafe {
            assert_context(state);
            Box::into_raw(Box::new(SuspendedChild {
                prefix: crate::cont::CoroFramePrefix {
                    resume: Some(resume_child),
                    destroy: Some(destroy_child),
                },
                config: config.cast(),
                owner,
                wait: role::restart_wait(
                    owner,
                    role_book::Slot::actor(0),
                    coro_state::hew_coro_state_waker(state),
                ),
                result,
                state,
            }))
            .cast()
        }
    }

    unsafe extern "C" fn drop_config(config: *mut c_void) {
        // SAFETY: Canonical teardown uniquely owns the initialized config, after frame destruction released all of its readers.
        unsafe {
            // SAFETY: canonical teardown owns the initialized config wrapper.
            let config = config.cast::<Config>().read();
            assert_eq!(config.destroyed.load(Ordering::Acquire), 1);
            assert_eq!(config.dropped.fetch_add(1, Ordering::AcqRel), 0);
        }
    }

    fn empty_set(max: i64) -> HewLocalPidId {
        empty_set_with_policy(max, RESTART_TEMPORARY)
    }

    fn empty_set_with_policy(max: i64, restart_policy: c_int) -> HewLocalPidId {
        let set = HewNativeChildSpec {
            restart_policy,
            role_kind: ROLE_KIND_SET,
            spawn: None,
            initial_count: -1,
            unbounded: 0,
            member_max: max,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };
        let mut fault = ptr::null_mut();
        // SAFETY: the generated descriptor has no initial members or config.
        let owner = unsafe {
            native_spawn_for_test(
                STRATEGY_ONE_FOR_ALL,
                3,
                5_000_000_000,
                ptr::null_mut(),
                None,
                &raw const set,
                1,
                &raw mut fault,
            )
        };
        assert!(fault.is_null());
        owner
    }

    #[test]
    fn transient_retirement_bounds_roster_scans_and_role_storage() {
        let _runtime = crate::runtime_test_guard();
        let baseline = local_handles::current_supervisor_identity_counts_for_test();
        let owner = empty_set_with_policy(1, RESTART_TRANSIENT);
        let pin = local_handles::pin_current_supervisor(owner).unwrap();
        let parent = pin.supervisor();
        // SAFETY: the pin retains the supervisor for this registration loop.
        let sup = unsafe { &*parent };
        let mut stale = HewLocalPidId::INVALID;
        for generation in 0..4_000 {
            // Exercise the same registration and decline paths as a start
            // and a terminal end, without scheduling a child in between.
            let identity = {
                let mut roster = sup.roster.lock_or_recover();
                let index = roster.register_member(&sup.book, 0, begin_child).unwrap();
                assert_eq!(roster.child_specs.len(), 1, "identity scan bound");
                assert_eq!(roster.children.len(), 1);
                assert_eq!(index, 0);
                roster.declarations[0].slots.push(index);
                roster.child_specs[index].identity
            };
            let token = local_handles::current_supervisor_role_owner(
                local_handles::hew_actor_handle_retain(owner),
                0,
                local_handles::SupervisorRoleKind::Actor,
            );
            sup.book.bind_member(0, token);
            assert_ne!(token, stale);
            if generation == 0 {
                stale = token;
            } else {
                let (_, old) = local_handles::current_actor_role_owner_slot(stale).unwrap();
                assert!(sup.book.read(|roles| roles.get(old).is_none()));
                assert_eq!(
                    local_handles::current_supervisor_identity_counts_for_test().1,
                    baseline.1 + 2,
                    "only the held tombstone and current role survive"
                );
                local_handles::hew_actor_handle_release(token);
            }
            mark_child_spec_spent(parent, identity);
        }
        local_handles::hew_actor_handle_release(stale);
        drop(pin);
        // SAFETY: the supervisor is live and has no active children.
        unsafe { hew_supervisor_stop(parent) };
        local_handles::hew_actor_handle_release(owner);
        assert_eq!(
            local_handles::current_supervisor_identity_counts_for_test(),
            baseline
        );
    }

    /// Four roles in identity order: an actor, a nested supervisor, then an
    /// actor set of two. Every spent subset is met by every failed role under
    /// every strategy, and only the roles still eligible come back.
    fn check_spent_roles_stay_down(declared: bool) {
        use super::super::restart_policy::choose_roles;
        let _runtime = crate::runtime_test_guard();
        let child = |role_kind, initial_count| HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind,
            spawn: Some(begin_child),
            initial_count,
            unbounded: 0,
            member_max: if role_kind == ROLE_KIND_SET { 2 } else { 0 },
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };
        let children = [
            child(ROLE_KIND_ACTOR, 0),
            child(ROLE_KIND_SUPERVISOR, 0),
            child(ROLE_KIND_SET, 2),
        ];
        // SAFETY: this test owns the supervisor, which never starts a child.
        let parent = lifecycle::new_supervisor(STRATEGY_ONE_FOR_ALL, 3, 5_000_000_000);
        // SAFETY: construction succeeded and nothing else frees the supervisor.
        let sup = unsafe { &*parent };
        let mut roster = sup.roster.lock_or_recover();
        let plan = register_native_roster(&sup.book, &mut roster, &children).unwrap();
        roster.declarations[2].slots.clone_from(&plan[2]);
        if !declared {
            // The C registration API leaves no declarations.
            roster.declarations.clear();
        }
        let identity = |slot: usize| roster.child_specs[slot].identity;
        let roles = [
            RestartChildRole::Actor(identity(plan[0][0])),
            RestartChildRole::Supervisor {
                index: plan[1][0],
                identity: roster.child_supervisor_specs[plan[1][0]]
                    .as_ref()
                    .unwrap()
                    .identity,
            },
            RestartChildRole::Actor(identity(plan[2][0])),
            RestartChildRole::Actor(identity(plan[2][1])),
        ];
        for spent in 0_u32..16 {
            let is_spent = |position: usize| spent & (1 << position) != 0;
            roster.child_specs[plan[0][0]].spent = is_spent(0);
            roster.child_supervisor_specs[plan[1][0]]
                .as_mut()
                .unwrap()
                .spent = is_spent(1);
            roster.child_specs[plan[2][0]].spent = is_spent(2);
            roster.child_specs[plan[2][1]].spent = is_spent(3);
            let declarations = restart::strategy_roles(&roster);
            let occupied: Vec<_> = restart::strategy_roles(&roster)
                .into_iter()
                .filter(|entry| !entry.roles.is_empty())
                .collect();
            for strategy in [
                STRATEGY_ONE_FOR_ONE,
                STRATEGY_ONE_FOR_ALL,
                STRATEGY_REST_FOR_ONE,
            ] {
                for (failed, &role) in roles.iter().enumerate() {
                    let alone = strategy == STRATEGY_ONE_FOR_ONE || (declared && failed >= 2);
                    let expected: Vec<_> = (0..roles.len())
                        .filter(|&position| !is_spent(failed) && !is_spent(position))
                        .filter(|&position| match strategy {
                            _ if alone => position == failed,
                            STRATEGY_ONE_FOR_ALL => true,
                            _ => position >= failed,
                        })
                        .map(|position| roles[position])
                        .collect();
                    let chosen = choose_roles(&declarations, strategy, role);
                    assert_eq!(
                        chosen, expected,
                        "spent {spent:04b}, strategy {strategy}, failed {failed}"
                    );
                    assert_eq!(
                        chosen,
                        choose_roles(&occupied, strategy, role),
                        "an empty declaration changed the group: spent {spent:04b}, \
                         strategy {strategy}, failed {failed}"
                    );
                }
            }
        }
        drop(roster);
        // SAFETY: the supervisor is live and holds no started child.
        unsafe { hew_supervisor_stop(parent) };
    }

    #[test]
    fn spent_supervisor_roles_stay_down_without_declarations() {
        check_spent_roles_stay_down(false);
    }

    #[test]
    fn spent_supervisor_roles_stay_down_under_declarations() {
        check_spent_roles_stay_down(true);
    }

    fn suspended_start(
        owner: HewLocalPidId,
        waker: &OwnedWaker,
    ) -> (*mut HewMemberStart, Arc<AtomicUsize>) {
        // SAFETY: transfer one initialized key buffer to the operation.
        unsafe {
            let dropped = Arc::new(AtomicUsize::new(0));
            let config = crate::mem::buf_try_alloc(std::mem::size_of::<Config>()).cast::<Config>();
            config.write(Config {
                destroyed: Arc::new(AtomicUsize::new(0)),
                dropped: Arc::clone(&dropped),
                ignore_cancellation: false,
                cancel_on_resume: false,
                hold_until_cancelled: Arc::default(),
                expected_cancellation: crate::fault::HEW_FAULT_CANCELLED,
            });
            let op = hew_supervisor_member_new(
                local_handles::hew_actor_handle_retain(owner),
                0,
                begin_child,
                config.cast(),
                Some(drop_config),
                waker.descriptor(),
                ptr::null(),
            );
            (op, dropped)
        }
    }

    #[test]
    fn cancelling_one_member_start_leaves_the_other_init_running() {
        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        let owner = empty_set(2);
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let (_, other) = crate::wake::blocking::Readiness::new();
        let (first, first_drop) = suspended_start(owner, &waker);
        let (second, second_drop) = suspended_start(owner, &other);
        // SAFETY: each operation and its generated frame have one poller.
        unsafe {
            // Both inits run: neither start waits for the other's.
            assert_eq!(hew_supervisor_member_poll(first, 0), 0);
            assert_eq!(hew_supervisor_member_poll(second, 0), 0);
            assert_eq!(
                hew_supervisor_member_poll(first, crate::fault::HEW_FAULT_CANCELLED),
                1
            );
            hew_supervisor_member_free(first);
            assert_eq!(first_drop.load(Ordering::Acquire), 1);
            // The cancellation reached only its own start.
            assert_eq!(hew_supervisor_member_poll(second, 0), 1);
            let mut token = HewLocalPidId::INVALID;
            let mut info = ptr::null();
            assert_eq!(
                hew_supervisor_member_take(second, &raw mut token, &raw mut info),
                0
            );
            hew_supervisor_member_free(second);
            assert_eq!(second_drop.load(Ordering::Acquire), 1);
            local_handles::hew_actor_handle_release(token);
            let parent = local_handles::pin_current_supervisor(owner)
                .unwrap()
                .supervisor();
            let roster = (*parent).roster.lock_or_recover();
            assert_eq!(roster.declarations[0].reserved, 0);
            assert_eq!(roster.declarations[0].slots.len(), 1);
            drop(roster);
            hew_supervisor_stop(parent);
            crate::supervisor::lifecycle::tests::wait_for_published_stops();
            local_handles::hew_actor_handle_release(owner);
        }
    }

    thread_local! {
        /// The worker-less scheduler a fixture runs ready turns on.
        static WORKER: std::cell::Cell<*const crate::scheduler::NoWorkerSchedulerForTest> =
            const { std::cell::Cell::new(ptr::null()) };
    }

    /// Run every turn and task that is ready, as an idle worker would.
    fn run_ready() {
        // SAFETY: the test that set the pointer keeps its scheduler installed.
        let worker = unsafe { &*WORKER.get() };
        while worker.activate_one_global() || worker.poll_one_task() {}
    }

    thread_local! {
        /// How many more fixture actors end on their first message.
        static ENDS_LEFT: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        /// Fixture actors constructed so far.
        static CONSTRUCTED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        /// The message types the fixture actors have handled, in order.
        static TURNS: std::cell::RefCell<Vec<i32>> = const { std::cell::RefCell::new(Vec::new()) };
        /// What another actor does to the published actor before its start
        /// resumes.
        static BEFORE_ADOPTION: std::cell::Cell<Option<fn(HewLocalPidId)>> =
            const { std::cell::Cell::new(None) };
    }

    /// Arrange the fixture: `ends` actors end on their first message, and
    /// `before_adoption` acts on each published actor before its start resumes.
    fn quick_fixture(ends: usize, before_adoption: Option<fn(HewLocalPidId)>) {
        ENDS_LEFT.set(ends);
        CONSTRUCTED.set(0);
        TURNS.with_borrow_mut(Vec::clear);
        BEFORE_ADOPTION.set(before_adoption);
    }

    unsafe extern "C-unwind" fn end_on_first_message(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut c_void,
        msg_type: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        TURNS.with_borrow_mut(|turns| turns.push(msg_type));
        let left = ENDS_LEFT.get();
        if left > 0 {
            ENDS_LEFT.set(left - 1);
            actor::hew_actor_self_stop();
        }
        ptr::null_mut()
    }

    /// Start a supervised actor as compiled code does. Its `init` queues its
    /// own first message, another message follows publication, and a worker
    /// is free before the start resumes.
    unsafe extern "C-unwind" fn start_quick_member(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        unsafe extern "C" fn release_state(_state: *mut c_void) {}
        unsafe extern "C-unwind" fn clone_state(_state: *const c_void) -> *mut c_void {
            crate::mem::buf_alloc(1)
        }
        CONSTRUCTED.set(CONSTRUCTED.get() + 1);
        // SAFETY: the invocation keeps its state and output slot live, and
        // the fixture owns the construction it nests in that state.
        unsafe {
            let mut construction = std::mem::MaybeUninit::uninit();
            coro_state::hew_coro_state_init_construction(construction.as_mut_ptr(), state);
            let construction = construction.as_mut_ptr();
            let mut fault = ptr::null_mut();
            let token = actor::hew_actor_construct_native(
                crate::mem::buf_alloc(1),
                1,
                end_on_first_message,
                release_state,
                clone_state,
                None,
                0,
                0,
                0,
                0,
                None,
                None,
                &raw mut fault,
                None,
                0,
                None,
                ptr::null_mut(),
                construction,
                0,
                ptr::null(),
            );
            assert_eq!(actor::hew_local_pid_send(token, 1, ptr::null_mut(), 0), 0);
            assert_eq!(
                actor::hew_actor_publish_native(
                    token,
                    ptr::null(),
                    0,
                    construction,
                    &raw mut fault
                ),
                0
            );
            coro_state::hew_coro_state_free(construction);
            let _ = actor::hew_local_pid_send(token, 2, ptr::null_mut(), 0);
            if let Some(act) = BEFORE_ADOPTION.get() {
                act(token);
            }
            run_ready();
            result.write(token);
            local_handles::hew_actor_handle_release(owner);
            coro_state::hew_coro_state_finish(state, 0);
            ptr::null_mut()
        }
    }

    /// Start one member of an empty temporary set and let every ready turn
    /// run. Returns the start's outcome, the member's state if it is still
    /// tracked, and the set's size.
    fn start_one_member() -> (c_int, Option<i32>, usize) {
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let owner = empty_set_with_policy(4, RESTART_TEMPORARY);
        // SAFETY: the operation is polled to completion before its take.
        unsafe {
            let op = hew_supervisor_member_new(
                local_handles::hew_actor_handle_retain(owner),
                0,
                start_quick_member,
                ptr::null_mut(),
                None,
                waker.descriptor(),
                ptr::null(),
            );
            assert_eq!(hew_supervisor_member_poll(op, 0), 1);
            let mut token = HewLocalPidId::INVALID;
            let mut info = ptr::null();
            let outcome = hew_supervisor_member_take(op, &raw mut token, &raw mut info);
            hew_supervisor_member_free(op);
            run_ready();
            let state = crate::lifetime::live_actors::pin_actor(token)
                .map(|pin| pin.actor().actor_state.load(Ordering::Acquire));
            let len = hew_supervisor_children_len(owner, 0);
            local_handles::hew_actor_handle_release(token);
            let parent = local_handles::pin_current_supervisor(owner)
                .unwrap()
                .supervisor();
            hew_supervisor_stop(parent);
            run_ready();
            local_handles::hew_actor_handle_release(owner);
            (outcome, state, usize::try_from(len).unwrap())
        }
    }

    /// Messages queued on a member before its start adopts it are its first
    /// turns, in the order they were sent.
    #[test]
    fn a_held_member_runs_its_queued_turns_in_order_once_adopted() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        quick_fixture(0, None);
        let (taken, state, len) = start_one_member();
        WORKER.set(ptr::null());
        assert_eq!(taken, 0, "the start reports Started");
        assert_eq!(TURNS.take(), vec![1, 2]);
        assert_eq!((state, len), (Some(HewActorState::Idle as i32), 1));
    }

    /// A member that another actor terminates or traps before its start
    /// adopts it ends without a turn, and adoption does not bring it back.
    #[test]
    fn a_member_ended_before_its_adoption_stays_ended() {
        fn terminate(token: HewLocalPidId) {
            let pin = crate::lifetime::live_actors::pin_actor(token).unwrap();
            // SAFETY: the pin keeps the actor live for the request.
            unsafe { actor::hew_actor_terminate(pin.as_ptr()) };
        }
        fn trap(token: HewLocalPidId) {
            let pin = crate::lifetime::live_actors::pin_actor(token).unwrap();
            // SAFETY: the pin keeps the actor live for the request.
            unsafe {
                actor::hew_actor_trap(
                    pin.as_ptr(),
                    crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED,
                );
            }
        }
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        for (name, end) in [
            ("terminate", terminate as fn(HewLocalPidId)),
            ("trap", trap),
        ] {
            quick_fixture(0, Some(end));
            let (_, state, len) = start_one_member();
            assert_eq!(TURNS.take(), Vec::<i32>::new(), "{name}: no handler runs");
            assert!(
                state.is_none_or(|state| state == HewActorState::Stopped as i32
                    || state == HewActorState::Crashed as i32),
                "{name}: the member stays ended, found state {state:?}"
            );
            assert_eq!(len, 0, "{name}: the set holds nobody");
        }
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A declared child or a counted member that ends on its first turn does
    /// not stop its supervisor from starting.
    #[test]
    fn a_supervisor_starts_when_an_initial_child_ends_on_its_first_turn() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        for (role_kind, initial_count, member_max) in
            [(ROLE_KIND_SET, 1, 4), (ROLE_KIND_ACTOR, 0, 0)]
        {
            quick_fixture(usize::MAX, None);
            let child = HewNativeChildSpec {
                restart_policy: RESTART_TEMPORARY,
                role_kind,
                spawn: Some(start_quick_member),
                initial_count,
                unbounded: 0,
                member_max,
                name: ptr::null(),
                stop_ns: 0,
                startup_rank: 0,
                dispatch: None,
                backoff_initial_ns: 0,
                backoff_maximum_ns: 0,
            };
            let mut fault = ptr::null_mut();
            // SAFETY: the descriptor's callback needs no config.
            let owner = unsafe {
                native_spawn_for_test(
                    STRATEGY_ONE_FOR_ALL,
                    3,
                    5_000_000_000,
                    ptr::null_mut(),
                    None,
                    &raw const child,
                    1,
                    &raw mut fault,
                )
            };
            let code = if fault.is_null() {
                0
            } else {
                // SAFETY: the spawn transferred its fault.
                unsafe { crate::fault::hew_fault_code(fault) }
            };
            run_ready();
            if owner != HewLocalPidId::INVALID {
                // SAFETY: the owner handle keeps the supervisor's identity.
                unsafe {
                    let parent = local_handles::pin_current_supervisor(owner)
                        .unwrap()
                        .supervisor();
                    hew_supervisor_stop(parent);
                }
                run_ready();
                local_handles::hew_actor_handle_release(owner);
            }
            assert_eq!(code, 0, "role kind {role_kind}: the supervisor starts");
            assert_eq!(
                TURNS.take(),
                vec![1],
                "the child took its first turn and ended"
            );
        }
        WORKER.set(ptr::null());
    }

    /// A permanent child's replacement that ends on its first turn is itself
    /// replaced: the restart does not give up because the replacement was quick.
    #[test]
    fn a_replacement_that_ends_on_its_first_turn_is_restarted_again() {
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        quick_fixture(2, None);
        let child = HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind: ROLE_KIND_ACTOR,
            spawn: Some(start_quick_member),
            initial_count: 0,
            unbounded: 0,
            member_max: 0,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };
        let mut fault = ptr::null_mut();
        // SAFETY: the descriptor's callback needs no config.
        let owner = unsafe {
            native_spawn_for_test(
                STRATEGY_ONE_FOR_ONE,
                5,
                5_000_000_000,
                ptr::null_mut(),
                None,
                &raw const child,
                1,
                &raw mut fault,
            )
        };
        assert!(fault.is_null());
        run_ready();
        // SAFETY: the owner handle keeps the supervisor's identity.
        let running = unsafe {
            let parent = local_handles::pin_current_supervisor(owner)
                .unwrap()
                .supervisor();
            let running = (*parent).running.load(Ordering::Acquire);
            hew_supervisor_stop(parent);
            running
        };
        run_ready();
        local_handles::hew_actor_handle_release(owner);
        WORKER.set(ptr::null());
        assert_eq!(
            (CONSTRUCTED.get(), running),
            (3, 1),
            "two quick incarnations are each replaced and the third stays up"
        );
        assert_eq!(crate::exit_status::final_exit_code(0), 0);
        crate::exit_status::reset_process_exit_status();
    }

    /// A member takes its first turn under its supervisor, however soon a
    /// worker is free: the start that ran reports that it started, and the
    /// member's end reaches the set.
    #[test]
    fn a_member_that_ends_on_its_first_turn_still_starts() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        quick_fixture(usize::MAX, None);
        let (_, waker) = crate::wake::blocking::Readiness::new();
        for policy in [RESTART_TEMPORARY, RESTART_TRANSIENT] {
            let owner = empty_set_with_policy(1, policy);
            // SAFETY: the operation is polled to completion before its take.
            unsafe {
                let op = hew_supervisor_member_new(
                    local_handles::hew_actor_handle_retain(owner),
                    0,
                    start_quick_member,
                    ptr::null_mut(),
                    None,
                    waker.descriptor(),
                    ptr::null(),
                );
                assert_eq!(hew_supervisor_member_poll(op, 0), 1);
                let mut token = HewLocalPidId::INVALID;
                let mut info = ptr::null();
                assert_eq!(
                    hew_supervisor_member_take(op, &raw mut token, &raw mut info),
                    0,
                    "a start that ran reports Started"
                );
                hew_supervisor_member_free(op);
                assert_eq!(hew_supervisor_children_len(owner, 0), 1);
                run_ready();
                assert_eq!(
                    hew_supervisor_children_len(owner, 0),
                    0,
                    "the member ended under its supervisor, which frees its place"
                );
                local_handles::hew_actor_handle_release(token);
                let parent = local_handles::pin_current_supervisor(owner)
                    .unwrap()
                    .supervisor();
                hew_supervisor_stop(parent);
                run_ready();
                local_handles::hew_actor_handle_release(owner);
            }
        }
        WORKER.set(ptr::null());
    }

    thread_local! {
        /// How many times the subtree under test has been constructed.
        static SUBTREES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        /// The construction whose leaf crashes before the parent adopts the
        /// subtree, counted from 1; 0 for none.
        static CRASHES_EARLY: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    unsafe extern "C-unwind" fn start_leaf(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        local_handles::hew_actor_handle_release(owner);
        // SAFETY: the invocation keeps its output and state live; the empty
        // actor owns no state.
        unsafe {
            let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, None);
            crate::lifetime::live_actors::mark_runtime_owned(&*actor);
            result.write(local_handles::hew_actor_handle_retain(
                (*actor).local_pid_id,
            ));
            coro_state::hew_coro_state_finish(state, 0);
        }
        ptr::null_mut()
    }

    fn permanent_role(
        role_kind: c_int,
        spawn: super::super::HewNativeChildSpawnFn,
    ) -> HewNativeChildSpec {
        HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind,
            spawn: Some(spawn),
            initial_count: 0,
            unbounded: 0,
            member_max: 0,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        }
    }

    /// Spawn a supervisor of one role, running ready turns while it waits.
    fn spawn_tree(max_restarts: i64, child: &HewNativeChildSpec) -> Result<HewLocalPidId, String> {
        spawn_group(
            STRATEGY_ONE_FOR_ONE,
            max_restarts,
            std::slice::from_ref(child),
        )
    }

    /// Spawn a supervisor of `children` under `strategy`, running ready turns
    /// while it waits.
    fn spawn_group(
        strategy: c_int,
        max_restarts: i64,
        children: &[HewNativeChildSpec],
    ) -> Result<HewLocalPidId, String> {
        let (_, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the descriptor outlives the operation, which owns no config
        // and is polled to completion before its take.
        unsafe {
            let op = hew_supervisor_native_spawn_new(
                strategy,
                max_restarts,
                60_000_000_000,
                ptr::null_mut(),
                None,
                children.as_ptr(),
                children.len(),
                waker.descriptor(),
                ptr::null(),
                ptr::null(),
            );
            while hew_supervisor_native_spawn_poll(op, 0) == 0 {
                // A refused spawn waits for its rollback, which needs a worker
                // to finish: the fault is already decided.
                if (*op).rollback.is_some() {
                    return Err(format!("fault code {}", (*(*op).fault).code()));
                }
                run_ready();
            }
            let mut fault = ptr::null_mut();
            let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
            hew_supervisor_native_spawn_free(op);
            if fault.is_null() {
                Ok(token)
            } else {
                let message = format!("fault code {}", (*fault).code());
                crate::fault::hew_fault_drop(fault);
                Err(message)
            }
        }
    }

    /// Crash the one leaf of the subtree `token`. No turn runs yet.
    fn trap_leaf(token: HewLocalPidId) {
        let pin = local_handles::pin_current_supervisor(token).expect("a live subtree");
        // SAFETY: the pin keeps the subtree live, and no turn runs before the
        // trap reads the leaf its roster holds.
        unsafe {
            let leaf = (*pin.supervisor()).roster.lock_or_recover().children[0];
            assert!(!leaf.is_null());
            actor::hew_actor_trap(leaf, crate::internal::types::HEW_TRAP_USER_PANIC);
        }
    }

    /// Crash the one leaf of the subtree `token`, and run every turn that
    /// follows: with no restart budget, the subtree gives up.
    fn crash_leaf(token: HewLocalPidId) {
        trap_leaf(token);
        run_ready();
    }

    /// The state of the own actor of the supervisor `token`.
    fn supervisor_actor_state(token: HewLocalPidId) -> i32 {
        let pin = local_handles::pin_current_supervisor(token).expect("a live supervisor");
        // SAFETY: the pin keeps the supervisor and its started actor live.
        unsafe {
            (*(*pin.supervisor()).self_actor())
                .actor_state
                .load(Ordering::Acquire)
        }
    }

    thread_local! {
        /// The state of a started subtree's own actor while the body that
        /// started it waits.
        static STATE_WHILE_WAITING: std::cell::Cell<i32> = const { std::cell::Cell::new(-1) };
    }

    #[repr(C)]
    struct WaitingBody {
        prefix: crate::cont::CoroFramePrefix,
        subtree: HewLocalPidId,
        result: *mut HewLocalPidId,
        state: *mut HewCoroState,
    }

    unsafe extern "C-unwind" fn resume_waiting_body(frame: *mut c_void) {
        // SAFETY: the invocation exclusively resumes this live fixture frame.
        unsafe {
            let frame = &mut *frame.cast::<WaitingBody>();
            STATE_WHILE_WAITING.set(supervisor_actor_state(frame.subtree));
            frame.result.write(frame.subtree);
            frame.prefix.resume = None;
            coro_state::hew_coro_state_finish(frame.state, 0);
        }
    }

    unsafe extern "C-unwind" fn destroy_waiting_body(frame: *mut c_void) {
        // SAFETY: final suspension transferred the unique frame here.
        drop(unsafe { Box::from_raw(frame.cast::<WaitingBody>()) });
    }

    /// Start a subtree, then wait once before returning it.
    unsafe extern "C-unwind" fn start_subtree_then_wait(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        local_handles::hew_actor_handle_release(owner);
        let subtree = spawn_tree(0, &permanent_role(ROLE_KIND_ACTOR, start_leaf))
            .expect("the subtree itself starts");
        assert_eq!(
            supervisor_actor_state(subtree),
            HewActorState::Constructing as i32,
            "a started subtree takes no turn before its parent adopts it"
        );
        Box::into_raw(Box::new(WaitingBody {
            prefix: crate::cont::CoroFramePrefix {
                resume: Some(resume_waiting_body),
                destroy: Some(destroy_waiting_body),
            },
            subtree,
            result,
            state,
        }))
        .cast()
    }

    /// A body that waits after it started a subtree may be waiting on that
    /// subtree, so the wait enables the subtree's turns.
    #[test]
    fn a_subtree_takes_turns_while_the_body_that_started_it_waits() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        STATE_WHILE_WAITING.set(-1);
        let root = spawn_tree(
            3,
            &permanent_role(ROLE_KIND_SUPERVISOR, start_subtree_then_wait),
        )
        .expect("the root starts");
        assert_eq!(STATE_WHILE_WAITING.get(), HewActorState::Idle as i32);
        assert!(live_subtree(root).is_some(), "the root adopted its subtree");
        stop_tree(root);
        WORKER.set(ptr::null());
    }

    /// Start a subtree of one leaf and no restart budget, as the compiled
    /// body of a nested supervisor role does. The construction
    /// `CRASHES_EARLY` names gives up before it returns to its parent.
    unsafe extern "C-unwind" fn start_subtree(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        local_handles::hew_actor_handle_release(owner);
        SUBTREES.set(SUBTREES.get() + 1);
        let token = spawn_tree(0, &permanent_role(ROLE_KIND_ACTOR, start_leaf))
            .expect("the subtree itself starts");
        if SUBTREES.get() == CRASHES_EARLY.get() {
            crash_leaf(token);
        }
        // SAFETY: the invocation keeps its output and state live.
        unsafe {
            result.write(token);
            coro_state::hew_coro_state_finish(state, 0);
        }
        ptr::null_mut()
    }

    /// The subtree that occupies the root's one nested role, if it is live.
    fn live_subtree(root: HewLocalPidId) -> Option<HewLocalPidId> {
        let pin = local_handles::pin_current_supervisor(root)?;
        // SAFETY: the pin keeps the root live.
        let token = unsafe { &(*pin.supervisor()).roster }
            .lock_or_recover()
            .child_supervisor_tokens[0];
        local_handles::pin_current_supervisor(token)
            .is_some()
            .then_some(token)
    }

    /// Stop `root` and run its teardown.
    fn stop_tree(root: HewLocalPidId) {
        if let Some(pin) = local_handles::pin_current_supervisor(root) {
            let sup = pin.supervisor();
            drop(pin);
            // SAFETY: the test owns the live root.
            unsafe { hew_supervisor_stop(sup) };
        }
        run_ready();
        local_handles::hew_actor_handle_release(root);
    }

    /// A root with budget 3 over a subtree with none. Construction `early` of
    /// the subtree gives up before the root adopts it; `after_start` crashes
    /// the adopted one. The root's own policy brings the subtree back.
    fn check_root_rules_on_its_subtree(early: usize, after_start: bool, constructions: usize) {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        SUBTREES.set(0);
        CRASHES_EARLY.set(early);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(3, &permanent_role(ROLE_KIND_SUPERVISOR, start_subtree));
        if after_start {
            let root = *root.as_ref().expect("the root starts");
            crash_leaf(live_subtree(root).expect("the root adopted its subtree"));
        }
        run_ready();
        let outcome = (
            root.clone().map(|root| live_subtree(root).is_some()),
            SUBTREES.get(),
            crate::program_end::is_requested(),
            crate::exit_status::final_exit_code(0),
        );
        assert_eq!(
            outcome,
            (Ok(true), constructions, false, 0),
            "(the root and whether its subtree is live, subtree constructions, \
             program end requested, exit code)"
        );
        stop_tree(root.unwrap());
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A subtree that gives up under its parent is the parent's to rule on.
    #[test]
    fn a_subtree_that_gives_up_after_adoption_is_restarted() {
        check_root_rules_on_its_subtree(0, true, 2);
    }

    /// The same failure before a starting parent adopts the subtree is still
    /// the parent's: the program does not end over it.
    #[test]
    fn a_subtree_that_gives_up_before_its_first_adoption_is_restarted() {
        check_root_rules_on_its_subtree(1, false, 2);
    }

    /// The same failure in a replacement subtree, before the parent that
    /// rebuilt it publishes it.
    #[test]
    fn a_replacement_subtree_that_gives_up_before_publication_is_restarted() {
        check_root_rules_on_its_subtree(2, true, 3);
    }

    /// A stop of a nested role that waits out its restart delay settles at
    /// once: the role is gone, its armed restart is cancelled and the subtree
    /// is not built again (spec 5.10.3, rule 5).
    #[test]
    fn a_stop_of_a_nested_role_in_its_restart_delay_settles_at_once() {
        const HOUR_NS: i64 = 3_600_000_000_000;
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        SUBTREES.set(0);
        CRASHES_EARLY.set(0);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(
            3,
            &HewNativeChildSpec {
                restart_policy: RESTART_TRANSIENT,
                backoff_initial_ns: HOUR_NS,
                backoff_maximum_ns: HOUR_NS,
                ..permanent_role(ROLE_KIND_SUPERVISOR, start_subtree)
            },
        )
        .expect("the root starts");
        crash_leaf(live_subtree(root).expect("the root adopted its subtree"));
        let slot = role_book::Slot::nested(0);
        let state = || {
            let pin = local_handles::pin_current_supervisor(root).expect("a live root");
            // SAFETY: the pin keeps the root live.
            let sup = unsafe { &*pin.supervisor() };
            (
                sup.book.read(|roles| roles.get(slot).unwrap().own()),
                sup.book.read(|roles| roles.get(slot).unwrap().is_held()),
                sup.restart_timers.state.lock_or_recover().armed.len(),
            )
        };
        assert_eq!(state().2, 1, "the subtree's restart is armed");
        let delayed = state();

        role::role_request(root, slot, crate::actor_native::EndCause::Stop);
        run_ready();
        assert_eq!(
            state(),
            (
                role::Ruling::Gone(ChildSlotReason::SupervisorShutdown),
                false,
                0
            ),
            "(ruling, stop held, armed restarts) after the stop; before it: {delayed:?}"
        );
        assert_eq!(SUBTREES.get(), 1, "the subtree is not built again");

        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A stop that reaches a nested role before its supervisor has ruled on
    /// the crash under it still settles the role: the ruling that arms the
    /// restart delay finds the stop, and cancels the restart.
    #[test]
    fn a_stop_ahead_of_a_nested_roles_delay_ruling_cancels_its_restart() {
        const HOUR_NS: i64 = 3_600_000_000_000;
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        SUBTREES.set(0);
        CRASHES_EARLY.set(0);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(
            3,
            &HewNativeChildSpec {
                restart_policy: RESTART_TRANSIENT,
                backoff_initial_ns: HOUR_NS,
                backoff_maximum_ns: HOUR_NS,
                ..permanent_role(ROLE_KIND_SUPERVISOR, start_subtree)
            },
        )
        .expect("the root starts");
        let slot = role_book::Slot::nested(0);
        trap_leaf(live_subtree(root).expect("the root adopted its subtree"));
        role::role_request(root, slot, crate::actor_native::EndCause::Stop);
        run_ready();
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live.
        let sup = unsafe { &*pin.supervisor() };
        let settled = (
            matches!(
                sup.book.read(|roles| roles.get(slot).unwrap().own()),
                role::Ruling::Gone(_)
            ),
            sup.book.read(|roles| roles.get(slot).unwrap().is_held()),
            sup.restart_timers.state.lock_or_recover().armed.len(),
            SUBTREES.get(),
        );
        drop(pin);
        assert_eq!(
            settled,
            (true, false, 0, 1),
            "(role gone, stop held, armed restarts, subtree constructions)"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// An actor role waiting out an hour-long restart delay under a
    /// transient policy.
    fn delayed_actor_role(policy: c_int) -> HewNativeChildSpec {
        const HOUR_NS: i64 = 3_600_000_000_000;
        HewNativeChildSpec {
            restart_policy: policy,
            backoff_initial_ns: HOUR_NS,
            backoff_maximum_ns: HOUR_NS,
            ..permanent_role(ROLE_KIND_ACTOR, start_leaf)
        }
    }

    /// Start an actor with handlers, whose graceful stop waits for its turn.
    unsafe extern "C-unwind" fn start_handling_leaf(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        local_handles::hew_actor_handle_release(owner);
        // SAFETY: as in `start_leaf`.
        unsafe {
            let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, Some(end_on_first_message));
            crate::lifetime::live_actors::mark_runtime_owned(&*actor);
            result.write(local_handles::hew_actor_handle_retain(
                (*actor).local_pid_id,
            ));
            coro_state::hew_coro_state_finish(state, 0);
        }
        ptr::null_mut()
    }

    /// Crash the incarnation in actor role `index` of `root`. No turn runs.
    fn trap_role(root: HewLocalPidId, index: usize) {
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live, and no turn runs before the
        // trap reads the incarnation its roster holds.
        unsafe {
            let child = (*pin.supervisor()).roster.lock_or_recover().children[index];
            assert!(!child.is_null());
            actor::hew_actor_trap(child, crate::internal::types::HEW_TRAP_USER_PANIC);
        }
    }

    /// Start a leaf whose crash another thread can only ask for: its own
    /// activation publishes it.
    unsafe extern "C-unwind" fn start_native_leaf(
        owner: HewLocalPidId,
        _config: *const c_void,
        result: *mut HewLocalPidId,
        _fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        local_handles::hew_actor_handle_release(owner);
        // SAFETY: as in `start_leaf`.
        unsafe {
            let actor = actor::hew_actor_spawn(ptr::null_mut(), 0, None);
            (*actor).native = Some(crate::actor_native::NativeActor::default());
            crate::lifetime::live_actors::mark_runtime_owned(&*actor);
            result.write(local_handles::hew_actor_handle_retain(
                (*actor).local_pid_id,
            ));
            coro_state::hew_coro_state_finish(state, 0);
        }
        ptr::null_mut()
    }

    /// A call refused by the receiver's budget asks for a crash that only the
    /// receiver's own turn publishes. Until then its caller gets no answer,
    /// and `restarted` already waits for the replacement.
    #[test]
    fn a_requested_crash_is_pending_before_its_actor_runs() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(3, &permanent_role(ROLE_KIND_ACTOR, start_native_leaf))
            .expect("the root starts");
        trap_role(root, 0);
        trap_role(root, 0);
        let (_, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the descriptor outlives the wait, which is freed below. The
        // refused reply gets its own sender reference, and the leaf is live
        // until its turn runs.
        let (answered, told, restarted, answered_after) = unsafe {
            let reply = crate::reply_channel::hew_reply_channel_new();
            crate::reply_channel::hew_reply_channel_retain(reply);
            {
                let pin = local_handles::pin_current_supervisor(root).expect("a live root");
                let leaf = (*pin.supervisor()).roster.lock_or_recover().children[0];
                (*leaf).native.as_ref().unwrap().answer_refused(reply);
            }
            let ready = || crate::reply_channel::hew_reply_channel_is_ready_for_test(reply);
            let answered = ready();
            let wait = role::restart_wait(root, Slot::actor(0), waker.descriptor());
            let told = hew_supervisor_native_restart_wait_poll(wait);
            run_ready();
            let restarted = hew_supervisor_native_restart_wait_poll(wait);
            hew_supervisor_native_restart_wait_free(wait);
            let answered_after = ready();
            crate::reply_channel::hew_reply_channel_free(reply);
            (answered, told, restarted, answered_after)
        };
        let settled = faults();
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
        assert!(
            !answered,
            "the caller heard of the crash before the supervisor"
        );
        assert!(answered_after, "the refused caller was never answered");
        assert_eq!(told, 0, "the role read as healthy with a crash on its way");
        assert_eq!(restarted, 1, "the replacement is in place");
        assert_eq!(settled, (true, 0), "(every record settled, exit status)");
    }

    /// `root`'s (running, cancelled, restarts charged, armed restarts), or
    /// `None` once it has ended.
    fn root_state(root: HewLocalPidId) -> Option<(i32, bool, u64, usize)> {
        let pin = local_handles::pin_current_supervisor(root)?;
        // SAFETY: the pin keeps the root live.
        let sup = unsafe { &*pin.supervisor() };
        Some((
            sup.running.load(Ordering::Acquire),
            sup.cancelled.load(Ordering::Acquire),
            sup.roster
                .lock_or_recover()
                .restart_times
                .recent(monotonic_time_ns(), u64::MAX),
            sup.restart_timers.armed_for_test(),
        ))
    }

    /// Fire every restart `root` has armed. The restarts it sends wait in
    /// the root's mailbox.
    fn elapse_delays(root: HewLocalPidId) {
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live.
        unsafe { &(*pin.supervisor()).restart_timers }.elapse_for_test();
    }

    /// Hold `root`'s construction, as a member's `init` under way does: the
    /// events it receives wait in its construction buffer.
    fn hold_construction(root: HewLocalPidId) {
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live.
        unsafe { &(*pin.supervisor()).constructing }.store(true, Ordering::Release);
    }

    /// End the construction `hold_construction` began, handing its buffered
    /// events to the supervisor in order.
    fn release_construction(root: HewLocalPidId) {
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        let sup = pin.supervisor();
        // SAFETY: the pin keeps the root and its own actor live.
        unsafe { flush_construction_events(sup, (*sup).self_actor()) };
    }

    /// Whether every crash record is settled, and the exit status they leave.
    fn faults() -> (bool, i64) {
        (
            !crate::exit_status::has_unsettled_faults(),
            crate::exit_status::final_exit_code(0),
        )
    }

    /// A stop that reaches a transient role after its restart delay has
    /// passed, but before the supervisor takes the restart, settles the role
    /// (spec 5.10.3, rule 5). The restart it overtook neither charges the
    /// budget nor stops the supervisor, and its crash stays unrecovered. The
    /// restart waits in the mailbox, or with `buffered` behind a
    /// construction.
    fn check_stop_overtakes_a_fired_restart(buffered: bool) {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(3, &delayed_actor_role(RESTART_TRANSIENT)).expect("the root starts");
        trap_role(root, 0);
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 0, 1)),
            "the restart is armed"
        );

        if buffered {
            hold_construction(root);
            elapse_delays(root);
            run_ready();
        } else {
            elapse_delays(root);
        }
        role::role_request(
            root,
            role_book::Slot::actor(0),
            crate::actor_native::EndCause::Stop,
        );
        if buffered {
            release_construction(root);
        }
        run_ready();
        assert_eq!(
            (root_state(root), faults()),
            (Some((1, false, 0, 0)), (true, 1)),
            "((running, cancelled, restarts charged, armed), (settled, exit)) \
             after the overtaken restart"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    #[test]
    fn a_stop_overtakes_a_fired_restart_in_the_mailbox() {
        check_stop_overtakes_a_fired_restart(false);
    }

    #[test]
    fn a_stop_overtakes_a_fired_restart_behind_a_construction() {
        check_stop_overtakes_a_fired_restart(true);
    }

    /// A stop held while a transient actor role's crash waits for its ruling
    /// is applied by the ruling that arms the restart delay: the role is
    /// gone and the restart cancelled (spec 5.10.3, rule 5).
    #[test]
    fn a_stop_ahead_of_an_actor_roles_delay_ruling_cancels_its_restart() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        let root = spawn_tree(3, &delayed_actor_role(RESTART_TRANSIENT)).expect("the root starts");
        trap_role(root, 0);
        role::role_request(
            root,
            role_book::Slot::actor(0),
            crate::actor_native::EndCause::Stop,
        );
        run_ready();
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live.
        let sup = unsafe { &*pin.supervisor() };
        let settled = (
            matches!(
                sup.book
                    .read(|roles| roles.get(role_book::Slot::actor(0)).unwrap().own()),
                role::Ruling::Gone(_)
            ),
            sup.roster.lock_or_recover().child_specs[0].spent,
            sup.restart_timers.armed_for_test(),
        );
        drop(pin);
        assert_eq!(
            settled,
            (true, true, 0),
            "(role gone, spent, armed restarts)"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A group restart that replaces a role whose delay has passed, but whose
    /// restart the supervisor has not yet taken, answers that role's crash:
    /// the budget is charged once, and both crashes are recovered (spec 5.4).
    /// The restart waits in the mailbox behind the crash, or with `buffered`
    /// behind a construction.
    fn check_group_restart_absorbs_a_fired_restart(buffered: bool) {
        const HOUR_NS: i64 = 3_600_000_000_000;
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        quick_fixture(0, None);
        let roles = [
            delayed_actor_role(RESTART_TRANSIENT),
            HewNativeChildSpec {
                startup_rank: 1,
                ..permanent_role(ROLE_KIND_ACTOR, start_leaf)
            },
            // A graceful stop: the group waits for this sibling's turn.
            HewNativeChildSpec {
                stop_ns: HOUR_NS,
                startup_rank: 2,
                ..permanent_role(ROLE_KIND_ACTOR, start_handling_leaf)
            },
        ];
        let root = spawn_group(STRATEGY_ONE_FOR_ALL, 1, &roles).expect("the root starts");
        trap_role(root, 0);
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 0, 1)),
            "the restart is armed"
        );

        if buffered {
            hold_construction(root);
            trap_role(root, 1);
            run_ready();
            elapse_delays(root);
            run_ready();
            release_construction(root);
        } else {
            trap_role(root, 1);
            elapse_delays(root);
        }
        run_ready();
        assert_eq!(
            (root_state(root), faults()),
            (Some((1, false, 1, 0)), (true, 0)),
            "((running, cancelled, restarts charged, armed), (settled, exit)) \
             after the group restart"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A group restart stops its roles one at a time. A role's restart delay
    /// that passes while the group still waits on a later-started sibling's
    /// stop, before the group reaches that role, is answered by the group:
    /// the restart its timer sends is not taken, and the budget is charged
    /// once (spec 5.4).
    #[test]
    fn a_group_restart_absorbs_a_restart_that_fires_while_it_stops_a_sibling() {
        const HOUR_NS: i64 = 3_600_000_000_000;
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        quick_fixture(0, None);
        let roles = [
            delayed_actor_role(RESTART_TRANSIENT),
            HewNativeChildSpec {
                startup_rank: 1,
                ..permanent_role(ROLE_KIND_ACTOR, start_leaf)
            },
            HewNativeChildSpec {
                stop_ns: HOUR_NS,
                startup_rank: 2,
                ..permanent_role(ROLE_KIND_ACTOR, start_quick_member)
            },
        ];
        let root = spawn_group(STRATEGY_ONE_FOR_ALL, 1, &roles).expect("the root starts");
        trap_role(root, 0);
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 0, 1)),
            "the restart is armed"
        );

        trap_role(root, 1);
        // A request queued behind the crash: the sibling's graceful stop
        // waits for it, and the group with it.
        {
            let pin = local_handles::pin_current_supervisor(root).expect("a live root");
            // SAFETY: the pin keeps the root live, and no turn runs before the
            // send reaches the incarnation its roster holds.
            unsafe {
                let winding = (*pin.supervisor()).roster.lock_or_recover().children[2];
                actor::hew_actor_send(winding, 1, ptr::null_mut(), 0);
            }
        }
        let pending = || {
            let pin = local_handles::pin_current_supervisor(root).expect("a live root");
            // SAFETY: the pin keeps the root live.
            unsafe { &(*pin.supervisor()).roster }
                .lock_or_recover()
                .pending_group_restart
                .is_some()
        };
        while !pending() {
            assert!(
                sched.activate_one_global() || sched.poll_one_task(),
                "the group waits on its sibling's stop"
            );
        }
        elapse_delays(root);
        run_ready();
        assert_eq!(
            (root_state(root), faults()),
            (Some((1, false, 1, 0)), (true, 0)),
            "((running, cancelled, restarts charged, armed), (settled, exit)) \
             after the group restart"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    /// A role the group took live crashes while the group still waits on a
    /// sibling's stop. The group answers that crash: it arms no delay of its
    /// own, so nothing restarts the role ahead of the group or charges the
    /// budget again. The role starts once, with the group (spec 5.3, 5.4).
    #[test]
    fn a_group_restart_answers_a_crash_of_a_role_it_took_live() {
        const HOUR_NS: i64 = 3_600_000_000_000;
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        quick_fixture(0, None);
        let roles = [
            delayed_actor_role(RESTART_TRANSIENT),
            HewNativeChildSpec {
                startup_rank: 1,
                ..permanent_role(ROLE_KIND_ACTOR, start_leaf)
            },
            // A graceful stop: the group waits for this sibling's turn.
            HewNativeChildSpec {
                stop_ns: HOUR_NS,
                startup_rank: 2,
                ..permanent_role(ROLE_KIND_ACTOR, start_quick_member)
            },
        ];
        let root = spawn_group(STRATEGY_ONE_FOR_ALL, 1, &roles).expect("the root starts");
        let child = |index: usize| {
            let pin = local_handles::pin_current_supervisor(root).expect("a live root");
            // SAFETY: the pin keeps the root live.
            unsafe { (*pin.supervisor()).roster.lock_or_recover().children[index] }
        };
        let pending = || {
            let pin = local_handles::pin_current_supervisor(root).expect("a live root");
            // SAFETY: the pin keeps the root live.
            unsafe { &(*pin.supervisor()).roster }
                .lock_or_recover()
                .pending_group_restart
                .is_some()
        };
        run_ready();
        let sibling = child(2);
        trap_role(root, 1);
        // A request queued behind the crash: the sibling's graceful stop
        // waits for it, and the group with it.
        // SAFETY: no turn runs before the send reaches the live sibling.
        unsafe { actor::hew_actor_send(sibling, 1, ptr::null_mut(), 0) };
        while !pending() {
            assert!(
                sched.activate_one_global() || sched.poll_one_task(),
                "the group waits on its sibling's stop"
            );
        }
        let first = child(0);
        assert!(
            !first.is_null(),
            "the group has not reached the delayed role"
        );
        // The freed role's address may be handed to its replacement, so
        // the incarnation is told apart by its pid.
        // SAFETY: the role is live until the trap below.
        let first = unsafe { (*first).local_pid_id };
        trap_role(root, 0);
        // Hold the sibling's turn back: the supervisor rules on the crash,
        // and any delay that crash armed comes due, while the group waits.
        let held = sched
            .take_global_with_queue_ref()
            .expect("the sibling's turn is queued");
        assert_eq!(held, sibling, "the sibling's turn is first");
        run_ready();
        elapse_delays(root);
        run_ready();
        assert!(pending(), "the group still waits on its sibling");
        crate::activation::activate_queued_actor(held, None);
        run_ready();
        let back = child(0);
        assert!(!back.is_null(), "the group brought the role back");
        assert_ne!(
            // SAFETY: the roster holds the live replacement.
            unsafe { (*back).local_pid_id },
            first,
            "the role back is a new incarnation"
        );
        assert_eq!(
            (root_state(root), faults()),
            (Some((1, false, 1, 0)), (true, 0)),
            "((running, cancelled, restarts charged, armed), (settled, exit)) \
             after the group restart"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    #[test]
    fn a_group_restart_absorbs_a_fired_restart_in_the_mailbox() {
        check_group_restart_absorbs_a_fired_restart(false);
    }

    #[test]
    fn a_group_restart_absorbs_a_fired_restart_behind_a_construction() {
        check_group_restart_absorbs_a_fired_restart(true);
    }

    /// A restart whose delay passed before a group restart replaced its role
    /// answers nothing once that replacement crashes in turn: the newer crash
    /// waits out its own delay, and the budget is charged once per restart
    /// applied (spec 5.4).
    #[test]
    fn a_stale_restart_does_not_overtake_a_newer_delay() {
        let _runtime = crate::runtime_test_guard();
        let sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        WORKER.set(&raw const sched);
        crate::exit_status::reset_process_exit_status();
        let roles = [
            delayed_actor_role(RESTART_TRANSIENT),
            HewNativeChildSpec {
                startup_rank: 1,
                ..permanent_role(ROLE_KIND_ACTOR, start_leaf)
            },
        ];
        let root = spawn_group(STRATEGY_ONE_FOR_ALL, 5, &roles).expect("the root starts");
        trap_role(root, 0);
        run_ready();
        let pin = local_handles::pin_current_supervisor(root).expect("a live root");
        // SAFETY: the pin keeps the root live.
        let send = unsafe { &(*pin.supervisor()).restart_timers }.fire_unsent_for_test();
        drop(pin);

        // The group restart replaces the role before its timer sends.
        trap_role(root, 1);
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 1, 0)),
            "the group restarted"
        );
        trap_role(root, 0);
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 1, 1)),
            "the newer delay is armed"
        );

        send();
        run_ready();
        assert_eq!(
            root_state(root),
            Some((1, false, 1, 1)),
            "(running, cancelled, restarts charged, armed) after the stale restart"
        );
        stop_tree(root);
        crate::exit_status::reset_process_exit_status();
        WORKER.set(ptr::null());
    }

    #[test]
    fn member_reservation_is_private_and_cancelled_keys_are_released_once() {
        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let owner = empty_set(1);
        // SAFETY: each operation is polled to completion before transfer.
        unsafe {
            let (first, first_drop) = suspended_start(owner, &waker);
            let (second, second_drop) = suspended_start(owner, &waker);
            assert_eq!(hew_supervisor_member_poll(first, 0), 0);
            assert_eq!(hew_supervisor_children_len(owner, 0), 0);
            assert_eq!(hew_supervisor_member_poll(second, 0), 1);
            let mut token = HewLocalPidId::INVALID;
            let mut info = ptr::null();
            assert_eq!(
                hew_supervisor_member_take(second, &raw mut token, &raw mut info),
                1
            );
            assert_eq!(second_drop.load(Ordering::Acquire), 0);
            assert_eq!(
                hew_supervisor_member_poll(first, crate::fault::HEW_FAULT_CANCELLED),
                1
            );
            assert_eq!(
                hew_supervisor_member_take(first, &raw mut token, &raw mut info),
                4
            );
            hew_supervisor_member_free(first);
            assert_eq!(first_drop.load(Ordering::Acquire), 1);
            assert_eq!(hew_supervisor_children_len(owner, 0), 0);
            let retry = hew_supervisor_member_retry(second, waker.descriptor());
            assert_eq!(hew_supervisor_member_poll(retry, 0), 0);
            assert_eq!(hew_supervisor_member_poll(retry, 0), 1);
            assert_eq!(
                hew_supervisor_member_take(retry, &raw mut token, &raw mut info),
                0
            );
            hew_supervisor_member_free(retry);
            assert_eq!(second_drop.load(Ordering::Acquire), 1);
            assert_eq!(hew_supervisor_children_len(owner, 0), 1);
            assert_ne!(token, HewLocalPidId::INVALID);
            local_handles::hew_actor_handle_release(token);
            let parent = local_handles::pin_current_supervisor(owner)
                .unwrap()
                .supervisor();
            hew_supervisor_stop(parent);
            crate::supervisor::lifecycle::tests::wait_for_published_stops();
            assert_eq!(hew_supervisor_children_len(owner, 0), 0);
            local_handles::hew_actor_handle_release(owner);
        }
    }

    #[test]
    fn supervisor_resumable_initial_construction_destroys_frame_before_config() {
        let _runtime = crate::runtime_test_guard();
        // A cancelled constructor may still return a child. A worker must
        // reclaim it once discard_native_result releases the final pin.
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        for (cancellation, ignore_cancellation, cancel_on_resume) in [
            (0, false, false),
            (crate::fault::HEW_FAULT_CANCELLED, false, false),
            (crate::fault::HEW_FAULT_CANCELLED, true, false),
            (crate::fault::HEW_FAULT_DEADLINE, false, false),
            (crate::fault::HEW_FAULT_DEADLINE, true, false),
            (0, true, true),
        ] {
            let expected_cancellation = if cancel_on_resume {
                crate::fault::HEW_FAULT_CANCELLED
            } else {
                cancellation
            };
            let destroyed = Arc::new(AtomicUsize::new(0));
            let dropped = Arc::new(AtomicUsize::new(0));
            let (ready, waker) = crate::wake::blocking::Readiness::new();
            let child = HewNativeChildSpec {
                restart_policy: RESTART_PERMANENT,
                role_kind: ROLE_KIND_ACTOR,
                spawn: Some(begin_child),
                initial_count: 0,
                unbounded: 0,
                member_max: 0,
                name: ptr::null(),
                stop_ns: 0,
                startup_rank: 0,
                dispatch: None,
                backoff_initial_ns: 0,
                backoff_maximum_ns: 0,
            };
            // SAFETY: the operation adopts one initialized config and all
            // descriptors remain live through begin; this host serializes polls.
            unsafe {
                let config =
                    crate::mem::buf_try_alloc(std::mem::size_of::<Config>()).cast::<Config>();
                config.write(Config {
                    destroyed: Arc::clone(&destroyed),
                    dropped: Arc::clone(&dropped),
                    ignore_cancellation,
                    cancel_on_resume,
                    hold_until_cancelled: Arc::default(),
                    expected_cancellation,
                });
                let op = hew_supervisor_native_spawn_new(
                    STRATEGY_ONE_FOR_ONE,
                    3,
                    5_000_000_000,
                    config.cast(),
                    Some(drop_config),
                    &raw const child,
                    1,
                    waker.descriptor(),
                    ptr::null(),
                    ptr::null(),
                );
                assert_eq!(hew_supervisor_native_spawn_poll(op, 0), 0);
                assert_eq!(destroyed.load(Ordering::Acquire), 0);
                assert_eq!(dropped.load(Ordering::Acquire), 0);
                while hew_supervisor_native_spawn_poll(op, cancellation) == 0 {
                    ready.wait();
                }
                assert_eq!(destroyed.load(Ordering::Acquire), 1);
                let mut fault = ptr::null_mut();
                let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
                hew_supervisor_native_spawn_free(op);
                if cancellation != 0 || cancel_on_resume {
                    assert_eq!(token, HewLocalPidId::INVALID);
                    assert!(!fault.is_null());
                    assert_eq!((*fault).code(), expected_cancellation);
                    crate::fault::hew_fault_drop(fault);
                } else {
                    assert!(fault.is_null());
                    let pin = local_handles::pin_current_supervisor(token).unwrap();
                    let parent = pin.supervisor();
                    drop(pin);
                    hew_supervisor_stop(parent);
                    crate::supervisor::lifecycle::tests::wait_for_published_stops();
                }
                assert_eq!(dropped.load(Ordering::Acquire), 1);
            }
        }
    }

    /// Restart the child from this thread, off the supervisor's own turn.
    ///
    /// # Safety
    /// `parent` is live and pinned by the caller.
    unsafe fn begin_restart(
        parent: *mut HewSupervisor,
        identity: u64,
        record: crate::exit_status::FaultRecord,
    ) -> FaultRuling {
        // SAFETY: forwarded from this function's contract.
        unsafe {
            restart::restart_children_for_strategy(
                parent,
                STRATEGY_ONE_FOR_ONE,
                RestartChildRole::Actor(identity),
                record,
            )
        }
    }

    /// Wait until `parent`'s group restart has begun constructing.
    ///
    /// # Safety
    ///
    /// `parent` stays live throughout the wait.
    unsafe fn wait_for_pending_construction(parent: *mut HewSupervisor) {
        loop {
            // SAFETY: forwarded from this function's contract.
            let constructing = unsafe { &(*parent).roster }
                .lock_or_recover()
                .pending_group_restart
                .as_ref()
                .is_some_and(|group| group.construction.is_some());
            if constructing {
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
    }

    #[test]
    fn supervisor_pending_restart_cancellation_drains_frame_before_config() {
        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        for ignore_cancellation in [false, true] {
            let destroyed = Arc::new(AtomicUsize::new(0));
            let dropped = Arc::new(AtomicUsize::new(0));
            let hold_until_cancelled = Arc::new(AtomicBool::new(false));
            let (_, waker) = crate::wake::blocking::Readiness::new();
            let child = HewNativeChildSpec {
                restart_policy: RESTART_PERMANENT,
                role_kind: ROLE_KIND_ACTOR,
                spawn: Some(begin_child),
                initial_count: 0,
                unbounded: 0,
                member_max: 0,
                name: ptr::null(),
                stop_ns: 0,
                startup_rank: 0,
                dispatch: None,
                backoff_initial_ns: 0,
                backoff_maximum_ns: 0,
            };
            // SAFETY: this test owns initial invocation, then transfers the
            // published parent to its ordinary restart and teardown owners.
            unsafe {
                let config =
                    crate::mem::buf_try_alloc(std::mem::size_of::<Config>()).cast::<Config>();
                config.write(Config {
                    destroyed: Arc::clone(&destroyed),
                    dropped: Arc::clone(&dropped),
                    ignore_cancellation,
                    cancel_on_resume: false,
                    hold_until_cancelled: Arc::clone(&hold_until_cancelled),
                    expected_cancellation: crate::fault::HEW_FAULT_CANCELLED,
                });
                let op = hew_supervisor_native_spawn_new(
                    STRATEGY_ONE_FOR_ONE,
                    3,
                    5_000_000_000,
                    config.cast(),
                    Some(drop_config),
                    &raw const child,
                    1,
                    waker.descriptor(),
                    ptr::null(),
                    ptr::null(),
                );
                assert_eq!(hew_supervisor_native_spawn_poll(op, 0), 0);
                assert_eq!(hew_supervisor_native_spawn_poll(op, 0), 1);
                let mut fault = ptr::null_mut();
                let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
                hew_supervisor_native_spawn_free(op);
                assert!(fault.is_null());
                let pin = local_handles::pin_current_supervisor(token).unwrap();
                let parent = pin.supervisor();
                let identity = (*parent).roster.lock_or_recover().child_specs[0].identity;
                destroyed.store(0, Ordering::Release);
                hold_until_cancelled.store(true, Ordering::Release);
                assert_eq!(
                    begin_restart(parent, identity, FaultRecord::from_raw(0)),
                    FaultRuling::ArmedForRestart
                );
                // The restart constructs once the failed child's stop has
                // finished on a worker.
                wait_for_pending_construction(parent);
                assert_eq!(destroyed.load(Ordering::Acquire), 0);
                drop(pin);
                hew_supervisor_stop(parent);
                crate::supervisor::lifecycle::tests::wait_for_published_stops();
                assert_eq!(destroyed.load(Ordering::Acquire), 1);
                assert_eq!(dropped.load(Ordering::Acquire), 1);
            }
        }
    }

    /// Counterfactual: the stop cancelled the pending restart before claiming
    /// teardown, so the declined restart started the root's own token stop,
    /// which won the claim. The losing stop then restored a cleanup root that
    /// the winner freed.
    #[test]
    fn supervisor_stop_keeps_teardown_over_the_restart_its_cancellation_declines() {
        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::RealSchedulerForTest::install();
        let destroyed = Arc::new(AtomicUsize::new(0));
        let dropped = Arc::new(AtomicUsize::new(0));
        let hold_until_cancelled = Arc::new(AtomicBool::new(false));
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let child = HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind: ROLE_KIND_ACTOR,
            spawn: Some(begin_child),
            initial_count: 0,
            unbounded: 0,
            member_max: 0,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };
        // SAFETY: this test owns initial invocation, then transfers the
        // published parent to its ordinary restart and teardown owners.
        unsafe {
            let config = crate::mem::buf_try_alloc(std::mem::size_of::<Config>()).cast::<Config>();
            config.write(Config {
                destroyed: Arc::clone(&destroyed),
                dropped: Arc::clone(&dropped),
                ignore_cancellation: false,
                cancel_on_resume: false,
                hold_until_cancelled: Arc::clone(&hold_until_cancelled),
                expected_cancellation: crate::fault::HEW_FAULT_CANCELLED,
            });
            let op = hew_supervisor_native_spawn_new(
                STRATEGY_ONE_FOR_ONE,
                3,
                5_000_000_000,
                config.cast(),
                Some(drop_config),
                &raw const child,
                1,
                waker.descriptor(),
                ptr::null(),
                ptr::null(),
            );
            assert_eq!(hew_supervisor_native_spawn_poll(op, 0), 0);
            assert_eq!(hew_supervisor_native_spawn_poll(op, 0), 1);
            let mut fault = ptr::null_mut();
            let token = hew_supervisor_native_spawn_take(op, &raw mut fault);
            hew_supervisor_native_spawn_free(op);
            assert!(fault.is_null());
            let pin = local_handles::pin_current_supervisor(token).unwrap();
            let parent = pin.supervisor();
            let identity = (*parent).roster.lock_or_recover().child_specs[0].identity;
            destroyed.store(0, Ordering::Release);
            hold_until_cancelled.store(true, Ordering::Release);
            let record = crate::exit_status::open_supervised_fault();
            assert_eq!(
                begin_restart(parent, identity, record),
                FaultRuling::ArmedForRestart
            );
            wait_for_pending_construction(parent);
            // Hold the stop between cancelling the constructor and settling
            // the group until the supervisor's own dispatch has ruled on the
            // declined restart. The hook registers nothing on the parent:
            // when the race is lost, another owner may already be freeing it.
            let (ready, restart_waker) = crate::wake::blocking::Readiness::new();
            let restart_waker = Arc::new(restart_waker);
            (*parent).book.register(&restart_waker);
            drop(pin);
            crate::supervisor::teardown::CONSTRUCTION_CANCELLED_HOOK.set(Some(Box::new(
                move || {
                    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
                    while crate::exit_status::supervised_fault_is_open(record) {
                        assert!(
                            ready.wait_until(deadline),
                            "the supervisor never ruled on the declined restart"
                        );
                    }
                    // Only the root's own stop unregisters it; a competing stop
                    // already took it. Fail before the stop touches the parent.
                    assert!(
                        crate::shutdown::is_supervisor_registered_for_test(parent),
                        "the declined restart must not take the stop's teardown"
                    );
                },
            )));
            hew_supervisor_stop(parent);
            crate::supervisor::lifecycle::tests::wait_for_published_stops();
            assert!(!crate::shutdown::is_supervisor_registered_for_test(parent));
            assert_eq!(destroyed.load(Ordering::Acquire), 1);
            assert_eq!(dropped.load(Ordering::Acquire), 1);
        }
    }

    #[test]
    fn native_spawn_entry_points_fail_closed_on_null() {
        static CONFIG_DROPS: std::sync::atomic::AtomicUsize =
            std::sync::atomic::AtomicUsize::new(0);
        unsafe extern "C" fn drop_test_config(_p: *mut c_void) {
            CONFIG_DROPS.fetch_add(1, Ordering::SeqCst);
        }

        // SAFETY: config came from buf_try_alloc; null waker/children/op/fault are tested.
        unsafe {
            CONFIG_DROPS.store(0, Ordering::SeqCst);
            let cfg = crate::mem::buf_try_alloc(8);
            assert!(!cfg.is_null());
            assert!(hew_supervisor_native_spawn_new(
                STRATEGY_ONE_FOR_ONE,
                1,
                1_000_000_000,
                cfg,
                Some(drop_test_config),
                ptr::null(),
                0,
                ptr::null(),
                ptr::null(),
                ptr::null(),
            )
            .is_null());
            assert_eq!(CONFIG_DROPS.load(Ordering::SeqCst), 1);

            let (_ready, waker) = crate::wake::blocking::Readiness::new();
            let cfg2 = crate::mem::buf_try_alloc(8);
            assert!(!cfg2.is_null());
            assert!(hew_supervisor_native_spawn_new(
                STRATEGY_ONE_FOR_ONE,
                1,
                1_000_000_000,
                cfg2,
                Some(drop_test_config),
                ptr::null(),
                1,
                waker.descriptor(),
                ptr::null(),
                ptr::null(),
            )
            .is_null());
            assert_eq!(CONFIG_DROPS.load(Ordering::SeqCst), 2);

            assert_eq!(hew_supervisor_native_spawn_poll(ptr::null_mut(), 0), 1);
            // The out-slot is lent empty; a dangling sentinel shows the null
            // operation clears it without reading or freeing it.
            let mut fault = ptr::NonNull::<HewFault>::dangling().as_ptr();
            assert_eq!(
                hew_supervisor_native_spawn_take(ptr::null_mut(), &raw mut fault),
                HewLocalPidId::INVALID
            );
            assert!(fault.is_null());
            assert_eq!(
                hew_supervisor_native_spawn_take(ptr::null_mut(), ptr::null_mut()),
                HewLocalPidId::INVALID
            );
            hew_supervisor_native_spawn_free(ptr::null_mut());
        }
    }

    #[test]
    fn spawn_take_with_null_fault_cleans_fault_or_retires_result_for_clean_free() {
        unsafe extern "C-unwind" fn dummy_spawn(
            _owner: HewLocalPidId,
            _cfg: *const c_void,
            _out: *mut HewLocalPidId,
            _fault: *mut *mut HewFault,
            _state: *mut HewCoroState,
        ) -> *mut c_void {
            ptr::null_mut()
        }

        let _runtime = crate::runtime_test_guard();
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        let bad_child = HewNativeChildSpec {
            restart_policy: RESTART_PERMANENT,
            role_kind: ROLE_KIND_SET,
            spawn: Some(dummy_spawn),
            initial_count: 0,
            unbounded: 0,
            member_max: 0,
            name: ptr::null(),
            stop_ns: 0,
            startup_rank: 0,
            dispatch: None,
            backoff_initial_ns: 0,
            backoff_maximum_ns: 0,
        };

        // SAFETY: both operations reach terminal state before `take` and `free`.
        unsafe {
            // Valid completed failed operation with null `fault` drops fault cleanly so `free` succeeds.
            let op_fail = hew_supervisor_native_spawn_new(
                STRATEGY_ONE_FOR_ONE,
                3,
                5_000_000_000,
                ptr::null_mut(),
                None,
                &raw const bad_child,
                1,
                waker.descriptor(),
                ptr::null(),
                ptr::null(),
            );
            assert!(!op_fail.is_null());
            assert_eq!(hew_supervisor_native_spawn_poll(op_fail, 0), 1);
            assert_eq!(
                hew_supervisor_native_spawn_take(op_fail, ptr::null_mut()),
                HewLocalPidId::INVALID
            );
            hew_supervisor_native_spawn_free(op_fail);

            // Valid completed succeeded operation with null `fault` retires supervisor cleanly so `free` succeeds.
            let op_ok = hew_supervisor_native_spawn_new(
                STRATEGY_ONE_FOR_ONE,
                3,
                5_000_000_000,
                ptr::null_mut(),
                None,
                ptr::null(),
                0,
                waker.descriptor(),
                ptr::null(),
                ptr::null(),
            );
            assert!(!op_ok.is_null());
            assert_eq!(hew_supervisor_native_spawn_poll(op_ok, 0), 1);
            assert_eq!(
                hew_supervisor_native_spawn_take(op_ok, ptr::null_mut()),
                HewLocalPidId::INVALID
            );
            hew_supervisor_native_spawn_free(op_ok);
        }
    }
}
