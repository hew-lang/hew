//! Resumable starts in one declared set. A reservation owns capacity but is
//! invisible to readers until the freshly initialized actor is adopted.

#[allow(
    clippy::wildcard_imports,
    reason = "supervision shares one private contract"
)]
use super::*;
use crate::failure_snapshot::FailureSnapshot;
use crate::lifetime::local_handles::{self, HeldSupervisorPin, HewLocalPidId, SupervisorPin};
use crate::wake::{HewWaker, OwnedWaker};

/// The generated config owns the exact keys until the adapter transfers
/// them. A restartable role keeps its copy and the code lease for replay.
#[derive(Debug)]
pub(super) struct MemberConfig {
    data: *mut c_void,
    release: Option<unsafe extern "C" fn(*mut c_void)>,
    _code: crate::code_owner::CodeRoot,
}

// SAFETY: only the serialized constructor reads the config and it owns
// every transferred field. The adapter may resume on another worker.
unsafe impl Send for MemberConfig {}
// SAFETY: shared references are confined to immutable replay keys. The
// invocation and roster retain their own leases across suspension.
unsafe impl Sync for MemberConfig {}

impl MemberConfig {
    unsafe fn adopt(
        data: *mut c_void,
        release: Option<unsafe extern "C" fn(*mut c_void)>,
        code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
    ) -> Self {
        Self {
            data,
            release,
            // SAFETY: the caller keeps the optional code lease live.
            _code: unsafe { crate::code_owner::CodeRoot::acquire(code_owner) },
        }
    }
}

impl InternalChildSpec {
    fn install_replay(&mut self, spawn: HewNativeChildSpawnFn, keys: MemberConfig) {
        debug_assert!(self.replay.is_none());
        self.native_spawn = Some(spawn);
        self.config = keys.data;
        self.replay = Some(Arc::new(keys));
    }
}

impl Drop for MemberConfig {
    fn drop(&mut self) {
        // SAFETY: ownership moved from the operation to at most one role.
        unsafe { declaration::release_unadopted_config(self.data, self.release) };
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(i32)]
enum Outcome {
    Started = 0,
    Full = 1,
    Stopping = 2,
    Faulted = 3,
    Cancelled = 4,
    StoppingConsumed = 5,
}

/// The affine operation is also the sealed key payload on refusal. It never
/// retains the previous poller's wake descriptor across a retry.
pub struct HewMemberStart {
    owner: HewLocalPidId,
    declaration: usize,
    spawn: HewNativeChildSpawnFn,
    config: Option<MemberConfig>,
    waker: Option<Arc<OwnedWaker>>,
    reservation: Option<HeldSupervisorPin>,
    invocation: Option<Box<native::NativeInvocation>>,
    /// The actor `init` returned, held undispatched until publication.
    built: Option<HewLocalPidId>,
    result: HewLocalPidId,
    failure: Option<Arc<FailureSnapshot>>,
    outcome: Option<Outcome>,
}

impl std::fmt::Debug for HewMemberStart {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewMemberStart")
            .field("owner", &self.owner)
            .field("declaration", &self.declaration)
            .field("outcome", &self.outcome)
            .finish_non_exhaustive()
    }
}

impl Drop for HewMemberStart {
    fn drop(&mut self) {
        local_handles::hew_actor_handle_release(self.result);
        local_handles::hew_actor_handle_release(self.owner);
    }
}

fn pin_owner(owner: HewLocalPidId) -> Option<SupervisorPin> {
    let hop = role::supervisor_owner(owner)?;
    local_handles::pin_current_supervisor(hop.token)
}

/// Borrow the handle. A stopped supervisor has no members.
#[no_mangle]
pub extern "C" fn hew_supervisor_children_len(owner: HewLocalPidId, declaration: u32) -> i64 {
    // The handle leases the incarnation's role book, even after teardown
    // closes the construction route. Never touch a closing allocation.
    role::supervisor_owner(owner).map_or(0, |hop| hop.book.member_count(declaration as usize))
}

/// Keep one initial member's evaluated constructor arguments for restart.
/// The template adapter runs only during private supervisor construction.
/// Each replay uses the same key adapter as an individually started member.
///
/// # Safety
/// Transfer the invocation's owned supervisor handle and one generated key
/// buffer, with the matching replay and cleanup adapters. The caller keeps
/// the optional code lease live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_replay(
    owner: HewLocalPidId,
    declaration: u32,
    spawn: HewNativeChildSpawnFn,
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
    code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
) {
    // SAFETY: the caller transfers the generated pack and lends its code lease.
    let keys = unsafe { MemberConfig::adopt(config, config_drop, code_owner) };
    let pin = local_handles::pin_current_supervisor(owner);
    local_handles::hew_actor_handle_release(owner);
    let Some(pin) = pin else { return };
    // SAFETY: the pin retains the private supervisor through this update.
    let mut roster = unsafe { &(*pin.supervisor()).roster }.lock_or_recover();
    let Some(slot) = roster.initial_member.take() else {
        std::process::abort();
    };
    let spec = &mut roster.child_specs[slot];
    if spec.member != Some(declaration as usize) {
        std::process::abort();
    }
    spec.install_replay(spawn, keys);
}

/// Transfer the set owner and a generated, uniquely owned key buffer.
///
/// # Safety
/// The adapter and cleanup thunk obey the generated config contract. The
/// caller retains the waker and optional code lease through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_new(
    owner: HewLocalPidId,
    declaration: u32,
    spawn: HewNativeChildSpawnFn,
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
    waker: *const HewWaker,
    code_owner: *const hew_cabi::code::HewCodeLeaseSlot,
) -> *mut HewMemberStart {
    // SAFETY: the caller transfers the generated pack and lends its code lease.
    let config = unsafe { MemberConfig::adopt(config, config_drop, code_owner) };
    if waker.is_null() {
        local_handles::hew_actor_handle_release(owner);
        return ptr::null_mut();
    }
    Box::into_raw(Box::new(HewMemberStart {
        owner,
        declaration: declaration as usize,
        spawn,
        config: Some(config),
        // SAFETY: the caller retains its descriptor for this call.
        waker: Some(Arc::new(unsafe { OwnedWaker::retain(&*waker) })),
        reservation: None,
        invocation: None,
        built: None,
        result: HewLocalPidId::INVALID,
        failure: None,
        outcome: None,
    }))
}

/// Consume a refused start, preserving its owner, adapter and keys.
///
/// # Safety
/// The caller uniquely owns the refusal and lends a live waker.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_retry(
    op: *mut HewMemberStart,
    waker: *const HewWaker,
) -> *mut HewMemberStart {
    // SAFETY: the refusal is exclusively transferred.
    let Some(start) = (unsafe { op.as_mut() }) else {
        return ptr::null_mut();
    };
    if waker.is_null() || !matches!(start.outcome, Some(Outcome::Full | Outcome::Stopping)) {
        std::process::abort();
    }
    // SAFETY: the caller retains its descriptor for this call.
    start.waker = Some(Arc::new(unsafe { OwnedWaker::retain(&*waker) }));
    start.outcome = None;
    op
}

impl SupervisorRoster {
    pub(super) fn refuses_starts(&self, sup: &HewSupervisor) -> bool {
        sup.cancelled.load(Ordering::Acquire)
            || sup.book.end.outermost().is_some()
            || self.stop_held.is_some()
    }
}

/// Whether this poll carries a cancellation, or the code that waits for the
/// start was cancelled.
fn start_cancelled(
    cancellation: i32,
    caller: *mut crate::cancel_token::HewCancellationToken,
) -> bool {
    cancellation != 0
        || (!caller.is_null()
            // SAFETY: the outer invocation owns the token throughout this poll.
            && unsafe { crate::cancel_token::hew_cancel_token_is_requested(caller) } != 0)
}

impl HewMemberStart {
    // The temporary adapter moves the pack on entry. Restartable adapters
    // only borrow it, so rollback can still hand it back for a retry.
    fn stopped_during_init(&self, roster: &SupervisorRoster) -> Outcome {
        if roster.declarations[self.declaration].spec.restart_policy == RESTART_TEMPORARY {
            Outcome::StoppingConsumed
        } else {
            Outcome::Stopping
        }
    }

    fn reserve(&mut self) -> Result<(), Outcome> {
        let pin = pin_owner(self.owner).ok_or(Outcome::Stopping)?;
        // SAFETY: the pin retains the roster, book and cancellation bit.
        let sup = unsafe { &*pin.supervisor() };
        let mut roster = sup.roster.lock_or_recover();
        if roster.refuses_starts(sup) || sup.running.load(Ordering::Acquire) == 0 {
            return Err(Outcome::Stopping);
        }
        let entry = roster
            .declarations
            .get_mut(self.declaration)
            .filter(|entry| entry.spec.role_kind == ROLE_KIND_SET)
            .ok_or(Outcome::Stopping)?;
        if entry.spec.unbounded == 0
            && sup.book.member_count(self.declaration) + entry.reserved >= entry.spec.member_max
        {
            return Err(Outcome::Full);
        }
        entry.reserved += 1;
        drop(roster);
        self.reservation = Some(pin.hold());
        Ok(())
    }

    /// Run the member's `init` beside the supervisor's turns and its other
    /// starts. The reservation alone holds the set's capacity meanwhile;
    /// nothing supervisor-wide waits for `init`.
    fn begin(&mut self, sup: &HewSupervisor) -> Result<(), Outcome> {
        let waker = self.waker.as_ref().expect("polling a start");
        if sup.roster.lock_or_recover().refuses_starts(sup) {
            return Err(Outcome::Stopping);
        }
        let config = self.config.as_ref().expect("owned keys");
        // SAFETY: the reservation retains this parent, and the operation
        // owns its config and invocation until the frame drains.
        self.invocation = Some(unsafe {
            native::NativeInvocation::new(
                ptr::from_ref(sup).cast_mut(),
                self.spawn,
                config.data.cast_const(),
                waker,
                native::caller_token(),
                native::Starts::Member,
            )
        });
        Ok(())
    }

    /// Publication joins the serialized section: no supervisor turn,
    /// construction or group restart runs beside it, and lifecycle events
    /// that arrive meanwhile are buffered as during construction. Register
    /// before releasing the lock guarding that decision so no completion
    /// notification can be missed. A supervisor that is stopping is not
    /// waited for: the publication it refuses stops the member.
    ///
    /// A start made from an `init` that the supervisor's own turn runs, as a
    /// restart's replacement, can publish only once that construction ends,
    /// so it waits until the construction is cancelled, which wakes the code
    /// that polls it. It is not registered: the end of that same turn would
    /// wake it and poll it again at once, without end.
    fn acquire_publication(&self, sup: &HewSupervisor) -> Option<bool> {
        let waker = self.waker.as_ref().expect("polling a start");
        let own_turn = crate::turn_wait::turn_actor()
            .is_some_and(|actor| ptr::eq(ptr::from_ref(actor), sup.self_actor().cast_const()));
        let roster = sup.roster.lock_or_recover();
        if roster.refuses_starts(sup) {
            roster.starts.unregister(waker);
            return Some(false);
        }
        if roster.dispatching
            || roster.pending_group_restart.is_some()
            || sup.constructing.load(Ordering::Acquire)
        {
            if own_turn {
                roster.starts.unregister(waker);
            } else {
                roster.starts.register(waker);
            }
            return None;
        }
        roster.starts.unregister(waker);
        sup.constructing.store(true, Ordering::Release);
        Some(true)
    }

    fn publish(&mut self, sup: &HewSupervisor, token: HewLocalPidId) -> Option<HewLocalPidId> {
        let (index, temporary) = {
            let mut roster = sup.roster.lock_or_recover();
            let index = roster.register_member(&sup.book, self.declaration, self.spawn)?;
            let spec = &mut roster.child_specs[index];
            let temporary = spec.restart_policy == RESTART_TEMPORARY;
            if !temporary {
                spec.install_replay(self.spawn, self.config.take().expect("replay config"));
            }
            (index, temporary)
        };
        // SAFETY: the reservation retains the owner and the invocation holds
        // the result token until adoption or rollback completes.
        let adopted = unsafe {
            declaration::adopt_native_child(
                ptr::from_ref(sup).cast_mut(),
                index,
                ROLE_KIND_SET,
                token,
            )
        };
        if !adopted {
            let mut roster = sup.roster.lock_or_recover();
            roster.child_specs[index].spent = true;
            let replay = roster.retire_member(index);
            drop(roster);
            // No role has been published, so this is the sole replay owner.
            if let Some(keys) = replay {
                self.config = Some(Arc::try_unwrap(keys).expect("unpublished replay keys"));
            }
            return None;
        }
        // A temporary handle is the incarnation. A restartable member
        // belongs to this exact supervisor, never a later incarnation of a
        // nested owner whose roster could reuse the same slot.
        let result = if temporary {
            local_handles::hew_actor_handle_retain(token)
        } else {
            let role = local_handles::current_supervisor_role_owner(
                local_handles::hew_actor_handle_retain(sup.local_pid_id),
                u32::try_from(index).expect("actor slot fits i32"),
                local_handles::SupervisorRoleKind::Actor,
            );
            sup.book.bind_member(index, role);
            role
        };
        Some(result)
    }

    /// Adopt the member `invocation` constructed, or stop it. Either way its
    /// first turn begins here, never before its supervisor could hold it.
    fn complete(
        &mut self,
        sup: &HewSupervisor,
        invocation: &native::NativeInvocation,
        token: HewLocalPidId,
        admission: Result<(), Outcome>,
    ) -> Outcome {
        let published = admission
            .is_ok()
            .then(|| self.publish(sup, token))
            .flatten();
        invocation.release_member();
        if let Some(result) = published {
            self.result = result;
            return Outcome::Started;
        }
        if let Some(pin) = crate::lifetime::live_actors::pin_actor(token) {
            let raw = ptr::from_ref(sup).cast_mut();
            if let Some(end) = pin.actor().native_completion().cloned() {
                retain_child_completion(raw, end);
            }
            let bound = sup.roster.lock_or_recover().declarations[self.declaration]
                .spec
                .stop_ns;
            // SAFETY: this completed but unadopted child remains runtime-owned.
            unsafe { child_stop::stop_detached(pin.as_ptr(), bound) };
        }
        admission
            .err()
            .unwrap_or_else(|| self.stopped_during_init(&sup.roster.lock_or_recover()))
    }

    fn poll(
        &mut self,
        cancellation: i32,
        through: &crate::turn_poll::ParkThrough,
    ) -> Option<Outcome> {
        if self.reservation.is_none() {
            if cancellation != 0 {
                return Some(Outcome::Cancelled);
            }
            if let Err(refusal) = self.reserve() {
                return Some(refusal);
            }
        }
        let raw = self.reservation.as_ref().expect("reserved").supervisor();
        // SAFETY: the pin remains in the reservation through publication.
        let sup = unsafe { &*raw };
        if self.invocation.is_none() {
            if cancellation != 0 {
                return Some(Outcome::Cancelled);
            }
            if let Err(outcome) = self.begin(sup) {
                return Some(outcome);
            }
        }
        let caller = native::caller_token();
        let invocation = self.invocation.as_mut().expect("constructor acquired");
        if self.built.is_none() {
            if cancellation != 0 {
                invocation.cancel(cancellation);
            }
            // SAFETY: this poll exclusively owns the boxed invocation and config.
            match unsafe { invocation.poll(Some(through)) }? {
                Ok(token) => self.built = Some(token),
                Err(fault) => {
                    self.invocation.take();
                    return Some(self.init_faulted(sup, fault, caller, cancellation));
                }
            }
        }
        #[cfg(test)]
        super::order_hooks::hit(super::order_hooks::Point::MemberBuilt, raw as usize);
        // A stackful init can park and observe cancellation before its poll
        // returns, and a cancellation may arrive while publication waits.
        // Recheck before publishing a member.
        let cancelled = start_cancelled(cancellation, caller);
        // A refusal is final. Publishing would ask again, and a held stop is
        // between two states while its supervisor's turn applies it.
        let admission = if cancelled {
            Err(Outcome::Cancelled)
        } else if self.acquire_publication(sup)? {
            Ok(())
        } else {
            #[cfg(test)]
            super::order_hooks::hit(super::order_hooks::Point::StartRefused, raw as usize);
            Err(self.stopped_during_init(&sup.roster.lock_or_recover()))
        };
        let token = self.built.take().expect("built member");
        let invocation = self.invocation.take().expect("constructor acquired");
        let outcome = self.complete(sup, &invocation, token, admission);
        if admission.is_ok() {
            // SAFETY: the reservation retains both the parent and its dispatch
            // actor until the buffered messages have been handed off.
            unsafe { flush_construction_events(raw, sup.self_actor()) };
        }
        Some(outcome)
    }

    fn init_faulted(
        &mut self,
        sup: &HewSupervisor,
        fault: *mut crate::fault::HewFault,
        caller: *mut crate::cancel_token::HewCancellationToken,
        cancellation: i32,
    ) -> Outcome {
        let cancelled = start_cancelled(cancellation, caller);
        // SAFETY: the invocation transferred its owned fault, while the
        // config still retains the diagnostic's code image.
        let fault = unsafe { Box::from_raw(fault) };
        if cancelled {
            return Outcome::Cancelled;
        }
        let roster = sup.roster.lock_or_recover();
        if roster.refuses_starts(sup) {
            return self.stopped_during_init(&roster);
        }
        drop(roster);
        // SAFETY: the defining image is retained until cleanup.
        self.failure = unsafe { fault.snapshot() }.or_else(|| {
            Some(Arc::new(FailureSnapshot::without_detail(
                fault.code(),
                fault.message(),
                fault.stage(),
            )))
        });
        Outcome::Faulted
    }

    fn finish(&mut self, outcome: Outcome) {
        if let Some(pin) = self.reservation.take() {
            // SAFETY: the pin retains this roster through the final update.
            let mut roster = unsafe { &(*pin.supervisor()).roster }.lock_or_recover();
            if outcome != Outcome::Started {
                roster.declarations[self.declaration].reserved -= 1;
            }
            let starts = Arc::clone(&roster.starts);
            drop(roster);
            starts.unregister(self.waker.as_ref().expect("start retained its waiter"));
            starts.notify();
        }
        self.waker.take();
        self.outcome = Some(outcome);
    }
}

/// Advance a start, or drain cancellation with its nonzero fault code.
///
/// # Safety
/// The caller owns this live operation exclusively until the poll returns.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_poll(
    op: *mut HewMemberStart,
    cancellation: i32,
) -> i32 {
    // The entry of the parkable span is the outermost runtime frame.
    let through = crate::turn_poll::ParkThrough::open();
    // SAFETY: the caller serializes every poll.
    let Some(start) = (unsafe { op.as_mut() }) else {
        return 1;
    };
    if start.outcome.is_none() {
        let Some(outcome) = start.poll(cancellation, &through) else {
            return 0;
        };
        start.finish(outcome);
    }
    1
}

/// Transfer the successful handle or borrow the init failure until free.
/// For `Full` (1) and `Stopping` (2), transfer this operation to the
/// sealed keys. For `StoppingConsumed` (5), return `Stopping(.None)`.
/// The caller frees the operation on every path without sealed keys.
///
/// # Safety
/// `op` is final and the caller provides writable result slots.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_take(
    op: *mut HewMemberStart,
    result: *mut HewLocalPidId,
    failure: *mut *const c_void,
) -> i32 {
    // SAFETY: the caller exclusively owns a final operation and output storage.
    unsafe {
        let start = &mut *op;
        result.write(std::mem::replace(&mut start.result, HewLocalPidId::INVALID));
        failure.write(
            start
                .failure
                .as_deref()
                .map_or(ptr::null(), |info| ptr::from_ref(info).cast()),
        );
        start.outcome.unwrap_or_else(|| std::process::abort()) as i32
    }
}

/// Drop a drained operation or the keys of a refused start.
///
/// # Safety
/// Transfer the unique operation, either unpolled or polled to completion.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_free(op: *mut HewMemberStart) {
    if !op.is_null() {
        // SAFETY: the caller transfers unique ownership after draining.
        let start = unsafe { Box::from_raw(op) };
        if start.reservation.is_some() {
            std::process::abort();
        }
    }
}
