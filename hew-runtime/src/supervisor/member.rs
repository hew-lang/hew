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
        unsafe { declaration::release_config(self.data, self.release) };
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
    /// Why there is no member, if the code that waits for the start was
    /// cancelled and so takes no outcome.
    unmade: Option<native::Unmade>,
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
    role::supervisor_owner(owner).map_or(0, |hop| {
        let count =
            |forest: &crate::supervision::Forest| forest.member_count(hop.book.node, declaration);
        i64::try_from(hop.book.tree.read(count)).unwrap_or(i64::MAX)
    })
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
        unmade: None,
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

/// Whether `sup` takes in no more members.
fn refuses_starts(sup: &HewSupervisor) -> bool {
    sup.cancelled.load(Ordering::Acquire)
        || sup
            .book
            .tree
            .read(|forest| forest.refuses_starts(sup.book.node))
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
        if refuses_starts(sup) {
            return Err(Outcome::Stopping);
        }
        let entry = roster
            .declarations
            .get_mut(self.declaration)
            .filter(|entry| entry.spec.role_kind == ROLE_KIND_SET)
            .ok_or(Outcome::Stopping)?;
        if entry.spec.unbounded == 0 {
            let left = usize::try_from(entry.spec.member_max - entry.reserved).unwrap_or(0);
            let set = u32::try_from(self.declaration).expect("a declaration index fits");
            let full =
                |forest: &crate::supervision::Forest| forest.has_members(sup.book.node, set, left);
            if sup.book.tree.read(full) {
                return Err(Outcome::Full);
            }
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
        if refuses_starts(sup) {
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

    /// Take in the member `invocation` constructed, in one step with the
    /// tree's leave to do so. `None` while a construction or a restart of the
    /// supervisor is under way: any change in the tree polls this again.
    ///
    /// A start made from an `init` that the supervisor's own turn runs can
    /// only be taken in once that construction is over, so it waits until the
    /// construction is cancelled, which wakes the code that polls it.
    fn publish(&mut self, sup: &HewSupervisor, token: HewLocalPidId) -> Option<Result<Orders, ()>> {
        use crate::supervision::{Admission, RoleIx};
        let waker = self.waker.as_ref().expect("polling a start");
        sup.book.tree.register(waker);
        let mut roster = sup.roster.lock_or_recover();
        let role = RoleIx(roster.last_identity + 1);
        let declared = roster.declarations[self.declaration]
            .spec
            .declared(self.declaration);
        let (admission, joined) =
            sup.book
                .tree
                .admit(sup.book.node, role, declared, tree::actor_id(token));
        match admission {
            Admission::Wait => return None,
            Admission::Refused => {
                sup.book.tree.wakers.unregister(waker);
                return Some(Err(()));
            }
            Admission::Joined => sup.book.tree.wakers.unregister(waker),
        }
        #[cfg(test)]
        super::order_hooks::hit(
            super::order_hooks::Point::MemberAdmitted,
            ptr::from_ref(sup) as usize,
        );
        let index = roster
            .register_member(&sup.book, self.declaration, self.spawn)
            .expect("a set's size fits its slots");
        let spec = &mut roster.child_specs[index];
        debug_assert_eq!(spec.identity, role.0);
        let stop_ns = spec.stop_ns;
        let temporary = spec.restart_policy == RESTART_TEMPORARY;
        if !temporary {
            spec.install_replay(self.spawn, self.config.take().expect("replay config"));
        }
        // From a reservation to a member of the set, under one lock.
        roster.declarations[self.declaration].reserved -= 1;
        let slot = u32::try_from(index).expect("actor slot fits i32");
        let orders = seat::install(
            sup,
            &mut roster,
            sup.berth(role, Slot::actor(slot), stop_ns),
            token,
            |_| joined,
        );
        drop(roster);
        // A temporary handle is the incarnation. A restartable member
        // belongs to this exact supervisor, never a later incarnation of a
        // nested owner whose roster could reuse the same slot.
        self.result = if temporary {
            local_handles::hew_actor_handle_retain(token)
        } else {
            let role = local_handles::current_supervisor_role_owner(
                local_handles::hew_actor_handle_retain(sup.local_pid_id),
                slot,
                local_handles::SupervisorRoleKind::Actor,
            );
            sup.book.bind_member(index, role);
            role
        };
        Some(Ok(orders))
    }

    /// Stop the member its set did not take in.
    fn discard(&self, sup: &HewSupervisor, token: HewLocalPidId) {
        let Some(pin) = crate::lifetime::live_actors::pin_actor(token) else {
            return;
        };
        let bound = {
            let mut roster = sup.roster.lock_or_recover();
            if let Some(end) = pin.actor().native_completion() {
                roster.retire(token, end);
            }
            roster.declarations[self.declaration].spec.stop_ns
        };
        let request = sup
            .book
            .tree
            .read(|forest| forest.end_of_late_child(sup.book.node));
        child_stop::end_detached(&pin, request, bound);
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
                Err(unmade) => {
                    self.invocation.take();
                    return Some(self.init_faulted(sup, unmade, caller, cancellation));
                }
            }
        }
        #[cfg(test)]
        super::order_hooks::hit(super::order_hooks::Point::MemberBuilt, raw as usize);
        // A stackful init can park and observe cancellation before its poll
        // returns, and a cancellation may arrive while publication waits.
        // Recheck before publishing a member.
        let cancelled = start_cancelled(cancellation, caller);
        let token = self.built.expect("built member");
        let published = if cancelled {
            Err(())
        } else {
            self.publish(sup, token)?
        };
        self.built = None;
        // Either way its first turn begins here, never before its supervisor
        // could hold it.
        let invocation = self.invocation.take().expect("constructor acquired");
        invocation.release_member();
        #[cfg(test)]
        super::order_hooks::hit(
            super::order_hooks::Point::MemberReleased,
            ptr::from_ref(sup) as usize,
        );
        if let Ok(orders) = published {
            orders.carry_out();
            return Some(Outcome::Started);
        }
        self.discard(sup, token);
        Some(if cancelled {
            Outcome::Cancelled
        } else {
            self.stopped_during_init(&sup.roster.lock_or_recover())
        })
    }

    fn init_faulted(
        &mut self,
        sup: &HewSupervisor,
        unmade: native::Unmade,
        caller: *mut crate::cancel_token::HewCancellationToken,
        cancellation: i32,
    ) -> Outcome {
        let cancelled = start_cancelled(cancellation, caller);
        if cancelled {
            self.unmade = Some(unmade);
            return Outcome::Cancelled;
        }
        let fault = match unmade.into_failure() {
            Ok(failure) => failure,
            Err(_) if refuses_starts(sup) => {
                return self.stopped_during_init(&sup.roster.lock_or_recover());
            }
            Err(cancellation) => cancellation,
        };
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
            drop(roster);
            // SAFETY: as above.
            unsafe { &(*pin.supervisor()).book }
                .tree
                .wakers
                .unregister(self.waker.as_ref().expect("start retained its waiter"));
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

/// The fault of the code whose wait for the start `cancellation` ended, with
/// what the member failed of.
///
/// # Safety
/// The caller exclusively owns a final operation and transfers the non-null
/// `cancellation`.
#[no_mangle]
pub unsafe extern "C" fn hew_supervisor_member_cancelled(
    op: *mut HewMemberStart,
    cancellation: *mut crate::fault::HewFault,
) -> *mut crate::fault::HewFault {
    // SAFETY: the caller transfers both, and the operation's config retains the
    // fault's code image while its description is captured.
    unsafe {
        let Some(unmade) = (*op).unmade.take() else {
            return cancellation;
        };
        let fault = Box::into_raw(Box::new(unmade.after(*Box::from_raw(cancellation))));
        crate::fault::hew_fault_rethrow_construction(fault);
        fault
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
