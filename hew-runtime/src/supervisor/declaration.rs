//! Native supervisor declarations and projection of stable roles.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// [`HewNativeChildSpec::role_kind`] for a declared actor child.
pub const ROLE_KIND_ACTOR: c_int = 0;
/// [`HewNativeChildSpec::role_kind`] for a declared supervisor child.
pub const ROLE_KIND_SUPERVISOR: c_int = 1;
/// An actor set occupies one declaration position.
pub const ROLE_KIND_SET: c_int = 2;

/// One declared child in construction order.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct HewNativeChildSpec {
    /// [`RESTART_PERMANENT`], [`RESTART_TRANSIENT`] or [`RESTART_TEMPORARY`].
    pub restart_policy: c_int,
    /// [`ROLE_KIND_ACTOR`], [`ROLE_KIND_SUPERVISOR`] or [`ROLE_KIND_SET`].
    pub role_kind: c_int,
    /// The adapter that produces one incarnation from the config.
    pub spawn: Option<HewNativeChildSpawnFn>,
    /// The declared child name as a NUL-terminated string, or null. It labels
    /// the child in the profiler's restart series and tree dump.
    pub name: *const c_char,
    /// Signed nanoseconds: `-1` for a stop with no bound (`stop: none`, or no
    /// clause), zero for immediate termination, positive for the child's
    /// graceful stop deadline.
    pub stop_ns: i64,
    /// Dependency-first rank among declarations; slots retain declaration order.
    pub startup_rank: u32,
    /// One only for a set declared without `max:`. An explicit zero permits no starts.
    pub unbounded: c_int,
    /// Declared actor interface and codec key, independent of its occupant.
    /// Nested supervisor declarations carry no actor dispatch.
    pub dispatch: Option<HewDispatchFn>,
    /// The child's effective restart delay in signed nanoseconds: its own
    /// `backoff:` clause, otherwise its supervisor's. Both zero restarts
    /// without delay.
    pub backoff_initial_ns: i64,
    pub backoff_maximum_ns: i64,
    /// -1 without a template, non-negative with a template, zero for a singleton.
    pub initial_count: i64,
    /// Non-negative for a bounded set, zero otherwise.
    pub member_max: i64,
}

impl HewNativeChildSpec {
    pub(super) fn valid_size(&self) -> bool {
        match self.role_kind {
            ROLE_KIND_SET => {
                let count_limit = match (self.unbounded, self.member_max) {
                    (1, 0) => i64::from(i32::MAX),
                    (0, max) if (0..=i64::from(i32::MAX)).contains(&max) => max,
                    _ => return false,
                };
                if self.spawn.is_some() {
                    (0..=count_limit).contains(&self.initial_count)
                } else {
                    self.initial_count == -1
                }
            }
            ROLE_KIND_ACTOR | ROLE_KIND_SUPERVISOR => {
                self.initial_count == 0
                    && self.unbounded == 0
                    && self.member_max == 0
                    && self.spawn.is_some()
            }
            _ => false,
        }
    }

    pub(super) fn kind(&self) -> c_int {
        if self.role_kind == ROLE_KIND_SET {
            ROLE_KIND_ACTOR
        } else {
            self.role_kind
        }
    }

    /// Both zero, or a positive initial delay no larger than the maximum.
    pub(crate) const fn valid_backoff(&self) -> bool {
        (self.backoff_initial_ns == 0 && self.backoff_maximum_ns == 0)
            || (self.backoff_initial_ns > 0 && self.backoff_maximum_ns >= self.backoff_initial_ns)
    }

    fn backoff(&self) -> RestartBackoff {
        RestartBackoff::configured(
            self.backoff_initial_ns.cast_unsigned(),
            self.backoff_maximum_ns.cast_unsigned(),
        )
    }
}

fn register_native_child(
    book: &RoleBook,
    s: &mut SupervisorRoster,
    child: &HewNativeChildSpec,
    member: Option<(usize, u64)>,
) -> Option<usize> {
    if child.stop_ns < -1 {
        return None;
    }
    // construction holds the owning supervisor mutex
    // throughout registration; this helper invokes no callbacks or waits.
    let invalid = crate::lifetime::local_handles::HewLocalPidId::INVALID;
    let next_identity = s.next_child_spec_identity.checked_add(1)?;
    let index = if child.role_kind == ROLE_KIND_SUPERVISOR {
        let spec = SupervisorChildSpec {
            spawn: child.spawn?,
            config: s.config_buf.cast_const(),
            identity: s.next_child_spec_identity,
            restart_policy: child.restart_policy,
            stop_ns: child.stop_ns,
            spent: false,
            backoff: child.backoff(),
        };
        // SAFETY: a reserved role starts vacant; construction publishes it.
        unsafe { s.push_nested(book, ptr::null_mut(), invalid, Some(spec)) }
    } else {
        let vacated = member.and_then(|(declaration, _)| s.declarations[declaration].vacant.pop());
        let index = vacated.unwrap_or(s.children.len());
        i32::try_from(index).ok()?;
        let mut spec = InternalChildSpec {
            identity: s.next_child_spec_identity,
            spent: false,
            name: ptr::null_mut(),
            crashes: 0,
            restart_policy: child.restart_policy,
            stop_ns: child.stop_ns,
            backoff: child.backoff(),
            config: s.config_buf,
            native_spawn: child.spawn,
            dispatch: child.dispatch,
            member: member.map(|(declaration, _)| declaration),
            replay: None,
        };
        if !child.name.is_null() {
            // SAFETY: the generated table stores each name as a C string literal.
            let name = unsafe { std::ffi::CStr::from_ptr(child.name) };
            let member_name = member.map(|(_, index)| {
                let mut bytes = name.to_bytes().to_vec();
                bytes.extend_from_slice(format!("[{index}]").as_bytes());
                std::ffi::CString::new(bytes).expect("member name contains no NUL")
            });
            let name = member_name.as_deref().unwrap_or(name);
            // SAFETY: the name remains live until strdup has copied it.
            spec.name = unsafe { crate::cabi::cstr_strdup(name.as_ptr()) };
        }
        let state = if member.is_some() && child.restart_policy == RESTART_TRANSIENT {
            // Explicit termination retires a transient member (§5.1).
            role_book::RoleState::new([false, false, true])
        } else {
            role_state(child.restart_policy)
        }
        .with_stop_bound(child.stop_ns);
        let state = if member.is_some() {
            state.for_member()
        } else {
            state
        };
        if vacated.is_some() {
            book.replace_member(index, state);
            s.child_specs[index] = spec;
        } else {
            book.declare(false, state);
            s.child_specs.push(spec);
            s.children.push(ptr::null_mut());
            s.child_count += 1;
        }
        index
    };
    s.next_child_spec_identity = next_identity;
    Some(index)
}

/// One position in the restart strategy. A set keeps each published actor
/// slot in start order, even when other declarations start between members.
pub(super) struct NativeDeclaration {
    pub(super) spec: HewNativeChildSpec,
    _name: Option<std::ffi::CString>,
    pub(super) slots: Vec<usize>,
    pub(super) reserved: i64,
    next_member: u64,
    // Retired slots can be reused within this declaration.
    vacant: Vec<usize>,
}

impl SupervisorRoster {
    /// A set occupies its declaration's rank even when members were
    /// admitted later. Teardown consumes the reverse of this same order.
    pub(super) fn native_startup_order(&self) -> Vec<u64> {
        let mut order = self.declarations.iter().collect::<Vec<_>>();
        order.sort_unstable_by_key(|entry| entry.spec.startup_rank);
        let mut identities = Vec::new();
        for entry in order {
            for &index in &entry.slots {
                if entry.spec.role_kind == ROLE_KIND_SUPERVISOR {
                    if let Some(spec) = &self.child_supervisor_specs[index] {
                        identities.push(spec.identity);
                    }
                } else {
                    identities.push(self.child_specs[index].identity);
                }
            }
        }
        identities
    }

    /// Remove a spent member from the live roster and release its replay
    /// configuration after unlocking. A stable role keeps its terminal ruling.
    pub(super) fn retire_member(&mut self, slot: usize) -> Option<Arc<member::MemberConfig>> {
        let spec = &mut self.child_specs[slot];
        let declaration = &mut self.declarations[spec.member?];
        spec.native_spawn.take()?;
        declaration.slots.retain(|&index| index != slot);
        declaration.vacant.push(slot);
        spec.release_name();
        spec.dispatch = None;
        spec.config = ptr::null_mut();
        spec.replay.take()
    }

    pub(super) fn register_member(
        &mut self,
        book: &RoleBook,
        declaration: usize,
        spawn: HewNativeChildSpawnFn,
    ) -> Option<usize> {
        let entry = &self.declarations[declaration];
        let descriptor = HewNativeChildSpec {
            spawn: Some(spawn),
            ..entry.spec
        };
        let ordinal = entry.next_member;
        let slot = register_native_child(book, self, &descriptor, Some((declaration, ordinal)))?;
        self.declarations[declaration].next_member += 1;
        Some(slot)
    }
}

/// Register singleton slots first so that an earlier set changing size cannot
/// renumber them in a replacement supervisor. Construction still follows the
/// compiler's topological order.
pub(super) fn register_native_roster(
    book: &RoleBook,
    roster: &mut SupervisorRoster,
    children: &[HewNativeChildSpec],
) -> Option<Vec<Vec<usize>>> {
    let mut projection = vec![None; children.len()];
    let mut plan = vec![Vec::new(); children.len()];
    for (position, child) in children.iter().enumerate() {
        let name = (!child.name.is_null()).then(|| {
            // SAFETY: descriptor names are NUL-terminated for this call.
            unsafe { std::ffi::CStr::from_ptr(child.name) }.to_owned()
        });
        let mut entry = NativeDeclaration {
            spec: HewNativeChildSpec {
                name: name.as_ref().map_or(ptr::null(), |n| n.as_ptr()),
                ..*child
            },
            _name: name,
            slots: Vec::new(),
            reserved: 0,
            next_member: 0,
            vacant: Vec::new(),
        };
        if child.role_kind != ROLE_KIND_SET {
            let index = register_native_child(book, roster, child, None)?;
            entry.slots.push(index);
            plan[position].push(index);
            projection[position] = Some(u32::try_from(index).ok()?);
        }
        roster.declarations.push(entry);
    }
    book.declarations.set(projection).ok()?;
    for (position, child) in children.iter().enumerate() {
        for _ in 0..child.initial_count {
            let index = roster.register_member(book, position, child.spawn?)?;
            plan[position].push(index);
        }
    }
    Some(plan)
}

pub(super) unsafe fn release_unadopted_config(
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
) {
    if !config.is_null() {
        if let Some(drop_fn) = config_drop {
            // SAFETY: the caller still owns the unadopted config and its fields.
            unsafe { drop_fn(config) };
        }
        // SAFETY: generated construction allocated this buffer with buf_malloc.
        unsafe { crate::mem::buf_free(config) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Install one freshly constructed incarnation into its registered declaration.
/// The caller owns construction and keeps the parent alive.
pub(super) unsafe fn adopt_native_child(
    sup: *mut HewSupervisor,
    index: usize,
    role_kind: c_int,
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> bool {
    if role_kind == ROLE_KIND_SUPERVISOR {
        let Some(pin) = crate::lifetime::local_handles::pin_current_supervisor(token) else {
            return false;
        };
        let nested = pin.supervisor();
        // SAFETY: construction retains the parent while the publish lock
        // serializes its cancellation snapshot and the ownership-edge store.
        let mut roster = unsafe { &(*sup).roster }.lock_or_recover();
        // SAFETY: Construction retains the parent; its roster lock serializes this child publication with cancellation.
        if unsafe { (*sup).cancelled.load(Ordering::Acquire) } {
            return false;
        }
        // SAFETY: the result transfers this fresh subtree, protected by its pin.
        unsafe {
            adopt_nested_edge(nested, sup, index, roster.nested_is_temporary(index));
            roots::hew_shutdown_unregister_supervisor(nested);
        }
        // SAFETY: the pin retains this fresh subtree.
        // A role published at construction holds no request to apply.
        let _ = unsafe { roster.publish_nested(&(*sup).book, index, nested, token) };
        return true;
    }
    if !matches!(role_kind, ROLE_KIND_ACTOR | ROLE_KIND_SET) {
        return false;
    }
    let Some(pin) = crate::lifetime::live_actors::pin_actor(token) else {
        return false;
    };
    let actor = pin.as_ptr();
    // SAFETY: construction retains the parent throughout this publication.
    let parent = unsafe { &*sup };
    let mut roster = parent.roster.lock_or_recover();
    if parent.cancelled.load(Ordering::Acquire)
        || (role_kind == ROLE_KIND_SET && roster.refuses_starts(parent))
    {
        return false;
    }
    // SAFETY: the pinned actor is live and this thread is the only writer of
    // its supervision edge.
    unsafe {
        (*actor).supervisor = sup.cast::<c_void>();
        #[expect(
            clippy::cast_possible_truncation,
            clippy::cast_possible_wrap,
            reason = "declared child index fits i32 for any declarable supervisor"
        )]
        {
            (*actor).supervisor_child_index = index as i32;
        }
    }
    // Adoption is the commit point: the roster takes the allocation from the
    // runtime, which would otherwise free it after its terminal cleanup. A
    // child that already ended or began retiring is not published.
    if !crate::lifetime::live_actors::adopt_supervised_child(pin.actor()) {
        return false;
    }
    roster.children[index] = actor;
    if let Some(position) = roster.child_specs[index].member {
        let entry = &mut roster.declarations[position];
        if role_kind == ROLE_KIND_SET {
            // Convert one reservation into a published slot atomically.
            entry.reserved -= 1;
        }
        entry.slots.push(index);
    }
    // A member's role is new, so it holds no request to apply.
    // SAFETY: construction retains the parent and the pin keeps `actor` live.
    let _ = unsafe {
        publish_actor(
            &(*sup).book,
            role_book::Slot::actor(u32::try_from(index).unwrap_or(u32::MAX)),
            actor,
        )
    };
    if let Some(set) = roster.child_specs[index].member {
        // SAFETY: construction retains the parent under the roster lock.
        unsafe { &(*sup).book }.publish_member(index, set);
    }
    true
}

/// Project a declared child's stable role from a supervisor or nested role.
/// Consumes the caller's `owner` value and returns an owned role value.
#[no_mangle]
pub extern "C" fn hew_supervisor_native_role_owner(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    nested: bool,
) -> crate::lifetime::local_handles::HewLocalPidId {
    use crate::lifetime::local_handles::SupervisorRoleKind;
    let slot = role::supervisor_owner(owner)
        .and_then(|hop| {
            hop.book.declarations.get().map(|slots| {
                slots
                    .get(slot as usize)
                    .copied()
                    .flatten()
                    .unwrap_or(u32::MAX)
            })
        })
        .unwrap_or(slot);
    crate::lifetime::local_handles::current_supervisor_role_owner(
        owner,
        slot,
        if nested {
            SupervisorRoleKind::Supervisor
        } else {
            SupervisorRoleKind::Actor
        },
    )
}

/// Request the end of the nested supervisor role `slot` under `owner`,
/// addressed to the role (spec 5.10.3, rule 5).
pub extern "C" fn hew_supervisor_native_role_request(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    terminate: c_int,
) {
    let cause = if terminate != 0 {
        crate::actor_native::EndCause::Terminate
    } else {
        crate::actor_native::EndCause::Stop
    };
    super::role::role_request(owner, role_book::Slot::nested(slot), cause);
}

/// Observe the end a role names for `stopped` (spec 5.10.4): the most recent
/// one that began or was requested, else the incarnation it holds, read from
/// the role's book.
///
/// # Safety
/// `waker` describes a live wake target for registration.
#[must_use]
pub unsafe extern "C" fn hew_supervisor_native_role_wait_new(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    waker: *const crate::wake::HewWaker,
    role_kind: c_int,
) -> *mut crate::actor_native::HewNativeActorWait {
    // SAFETY: registration retains the caller's live descriptor.
    unsafe {
        crate::actor_native::role_wait(
            owner,
            Slot::new(slot, role_kind == ROLE_KIND_SUPERVISOR),
            waker,
        )
    }
}

/// Copy a nested incarnation identity while the caller pins its owner.
pub(crate) fn nested_child_token(
    supervisor: *mut HewSupervisor,
    slot: u32,
) -> Option<crate::lifetime::local_handles::HewLocalPidId> {
    // SAFETY: the owner pin retains the roster's allocation through the lock.
    let roster = unsafe { &(*supervisor).roster }.lock_or_recover();
    let index = slot as usize;
    if roster.child_supervisors.get(index)?.is_null() {
        return None;
    }
    roster.child_supervisor_tokens.get(index).copied()
}

#[allow(
    unused_unsafe,
    reason = "test-owned raw supervisors often group several unsafe operations"
)]
#[expect(
    clippy::undocumented_unsafe_blocks,
    reason = "supervisor unit tests — safety invariants are documented per-test in comments"
)]
#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use std::sync::atomic::AtomicUsize;

    macro_rules! locked_roster {
        ($sup:expr) => {{
            unsafe { &(*$sup).roster }
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
        }};
    }

    use super::*;
    use crate::supervisor::test_tree::noop_child_dispatch;

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn stopped_supervisor_dispatch_settles_each_delivered_construction_fault() {
        use crate::supervisor::ChildSupervisorEscalation;
        let _runtime = crate::runtime_test_guard();
        // SAFETY: the test exclusively owns the stopped parent and typed events.
        unsafe {
            let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 0, 5_000_000_000);
            let actor_record = crate::exit_status::open_supervised_fault();
            let nested_record = crate::exit_status::open_supervised_fault();
            let mut actor_event = ChildEvent {
                child_index: 0,
                child_id: 123,
                exit_state: HewActorState::Crashed as i32,
                end_reason: crate::internal::types::ActorEndReason::from_terminal(
                    HewActorState::Crashed as i32,
                    false,
                ),
                crash_code: 212,
                fault_record: actor_record.as_raw(),
                declared: false,
            };
            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                sup.cast(),
                HewSysMsg::ChildCrashed as i32,
                (&raw mut actor_event).cast(),
                std::mem::size_of_val(&actor_event),
            );
            let mut nested_event = ChildSupervisorEscalation {
                supervisor_index: 0,
                child_token: (*sup).local_pid_id,
                exit_state: HewActorState::Crashed as i32,
                crash_code: 0,
                fault_record: nested_record.as_raw(),
                declared: false,
            };
            supervisor_sys_dispatch_impl(
                ptr::null_mut(),
                sup.cast(),
                HewSysMsg::ChildSupervisorEscalated as i32,
                (&raw mut nested_event).cast(),
                std::mem::size_of_val(&nested_event),
            );
            assert!(!crate::exit_status::supervised_fault_is_open(actor_record));
            assert!(!crate::exit_status::supervised_fault_is_open(nested_record));
            hew_supervisor_stop(sup);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn supervisor_construction_cancellation_settles_all_buffered_lifecycle_records() {
        use crate::supervisor::{
            admit_child_event, publish_supervisor_cancellation, ChildSupervisorEscalation,
            ChildSupervisorStopped, ConstructionEvent,
        };
        let _runtime = crate::runtime_test_guard();
        // SAFETY: this test exclusively owns the supervisor until stop.
        unsafe {
            let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 3, 5_000_000_000);
            (*sup).constructing.store(true, Ordering::Release);
            let actor_record = crate::exit_status::open_supervised_fault();
            let nested_record = crate::exit_status::open_supervised_fault();
            assert!(admit_child_event(
                sup,
                ConstructionEvent::Actor(ChildEvent {
                    child_index: 0,
                    child_id: 123,
                    exit_state: HewActorState::Crashed as i32,
                    end_reason: crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Crashed as i32,
                        false
                    ),
                    crash_code: 212,
                    fault_record: actor_record.as_raw(),
                    declared: false,
                })
            ));
            assert!(admit_child_event(
                sup,
                ConstructionEvent::Escalated(ChildSupervisorEscalation {
                    supervisor_index: 0,
                    child_token: (*sup).local_pid_id,
                    exit_state: HewActorState::Crashed as i32,
                    crash_code: 0,
                    fault_record: nested_record.as_raw(),
                    declared: false,
                })
            ));
            let stopped = ConstructionEvent::Stopped(ChildSupervisorStopped {
                supervisor_index: 0,
                child_token: (*sup).local_pid_id,
            });
            assert!(admit_child_event(sup, stopped));
            assert_eq!(locked_roster!(sup).construction_events.len(), 3);
            assert!(crate::exit_status::supervised_fault_is_open(actor_record));
            assert!(crate::exit_status::supervised_fault_is_open(nested_record));
            publish_supervisor_cancellation(sup);
            assert!(locked_roster!(sup).construction_events.is_empty());
            assert!(!crate::exit_status::supervised_fault_is_open(actor_record));
            assert!(!crate::exit_status::supervised_fault_is_open(nested_record));
            assert!(!admit_child_event(sup, stopped));
            hew_supervisor_stop(sup);
        }
    }

    /// A child's graceful stop carries no fault: a supervisor that is stopping
    /// and never restarts it leaves the run successful.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn cancelling_a_graceful_restart_is_no_fault() {
        use crate::supervisor::{
            admit_child_event, publish_supervisor_cancellation, ConstructionEvent,
        };
        let _runtime = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: this test exclusively owns the supervisor until stop.
        unsafe {
            let sup = new_supervisor(STRATEGY_ONE_FOR_ONE, 3, 5_000_000_000);
            (*sup).constructing.store(true, Ordering::Release);
            assert!(admit_child_event(
                sup,
                ConstructionEvent::Actor(ChildEvent {
                    child_index: 0,
                    child_id: 123,
                    exit_state: HewActorState::Stopped as i32,
                    end_reason: crate::internal::types::ActorEndReason::from_terminal(
                        HewActorState::Stopped as i32,
                        false
                    ),
                    crash_code: 0,
                    fault_record: FaultRecord::NONE.as_raw(),
                    declared: false,
                })
            ));
            publish_supervisor_cancellation(sup);
            assert_eq!(crate::exit_status::final_exit_code(0), 0);
            hew_supervisor_stop(sup);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod native_wiring_fixture {
        use super::*;
        pub(super) static DROPS: AtomicUsize = AtomicUsize::new(0);
        pub(super) static CALLS: std::sync::Mutex<Vec<usize>> = std::sync::Mutex::new(Vec::new());
        pub(super) unsafe extern "C" fn drop_config(_config: *mut c_void) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }
        pub(super) unsafe extern "C-unwind" fn prerequisite(
            owner: crate::lifetime::local_handles::HewLocalPidId,
            config: *const c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut c_void {
            let token = (|| {
                let pin = crate::lifetime::local_handles::pin_current_supervisor(owner).unwrap();
                // SAFETY: the pin retains the supervisor for this roster snapshot.
                let running = unsafe { &(*pin.supervisor()).running };
                assert_eq!(running.load(Ordering::Acquire), 0);
                let roster = unsafe { &(*pin.supervisor()).roster }.lock_or_recover();
                assert_eq!(roster.child_specs.len(), 2);
                assert_eq!(roster.child_specs[0].identity, 1);
                assert_eq!(roster.child_specs[1].identity, 2);
                drop(roster);
                let role = crate::lifetime::local_handles::current_supervisor_role_owner(
                    owner,
                    1,
                    crate::lifetime::local_handles::SupervisorRoleKind::Actor,
                );
                let (root, dispatch) = crate::supervisor::actor_role_export_metadata(role)
                    .expect("declared interface is available before any worker is spawned");
                assert_eq!(root, owner);
                assert_eq!(dispatch, noop_child_dispatch as *const () as usize);
                CALLS.lock().unwrap().push(1);
                // SAFETY: the fixture provides its live one-byte config.
                if unsafe { *config.cast::<u8>() } == 1 {
                    return crate::lifetime::local_handles::HewLocalPidId::INVALID;
                }
                // SAFETY: an empty legacy actor owns no state fields or handlers.
                let actor = unsafe {
                    actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch))
                };
                // SAFETY: successful spawn publishes the direct token.
                crate::lifetime::local_handles::hew_actor_handle_retain(unsafe {
                    (*actor).local_pid_id
                })
            })();
            // SAFETY: the invocation owns its output and completion slots.
            unsafe {
                *result = token;
                crate::coro_state::hew_coro_state_finish(state, 0);
            }
            std::ptr::null_mut()
        }
        pub(super) unsafe extern "C-unwind" fn dependent(
            owner: crate::lifetime::local_handles::HewLocalPidId,
            _config: *const c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut c_void {
            let token = {
                CALLS.lock().unwrap().push(0);
                let sibling = crate::supervisor::hew_supervisor_native_role_owner(owner, 1, false);
                assert!(crate::supervisor::current_actor_role_identity(sibling).is_some());
                // SAFETY: an empty legacy actor owns no state fields or handlers.
                let actor = unsafe {
                    actor::hew_actor_spawn(ptr::null_mut(), 0, Some(noop_child_dispatch))
                };
                // SAFETY: successful spawn publishes the direct token.
                crate::lifetime::local_handles::hew_actor_handle_retain(unsafe {
                    (*actor).local_pid_id
                })
            };
            // SAFETY: the invocation owns its output and completion slots.
            unsafe {
                *result = token;
                crate::coro_state::hew_coro_state_finish(state, 0);
            }
            std::ptr::null_mut()
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn native_wiring_registers_declarations_then_constructs_dependencies_and_rolls_back() {
        use super::{native_spawn_for_test, HewNativeChildSpec, ROLE_KIND_ACTOR};
        use native_wiring_fixture::{dependent, drop_config, prerequisite, CALLS, DROPS};
        let _runtime = crate::runtime_test_guard();
        for (fail, malformed_order) in [(false, false), (true, false), (false, true)] {
            DROPS.store(0, Ordering::SeqCst);
            CALLS.lock().unwrap().clear();
            let mut children = [
                HewNativeChildSpec {
                    restart_policy: RESTART_PERMANENT,
                    role_kind: ROLE_KIND_ACTOR,
                    spawn: Some(dependent),
                    initial_count: 0,
                    unbounded: 0,
                    member_max: 0,
                    name: ptr::null(),
                    stop_ns: 0,
                    startup_rank: 1,
                    dispatch: Some(noop_child_dispatch),
                    backoff_initial_ns: 0,
                    backoff_maximum_ns: 0,
                },
                HewNativeChildSpec {
                    restart_policy: RESTART_PERMANENT,
                    role_kind: ROLE_KIND_ACTOR,
                    spawn: Some(prerequisite),
                    initial_count: 0,
                    unbounded: 0,
                    member_max: 0,
                    name: ptr::null(),
                    stop_ns: 0,
                    startup_rank: 0,
                    dispatch: Some(noop_child_dispatch),
                    backoff_initial_ns: 0,
                    backoff_maximum_ns: 0,
                },
            ];
            if malformed_order {
                children[1].startup_rank = 1;
            }
            // SAFETY: construction adopts the unique one-byte config and consumes
            // the live descriptors; the local fault is released below.
            unsafe {
                let config = crate::mem::buf_try_alloc(1).cast::<u8>();
                *config = u8::from(fail);
                let mut fault = ptr::null_mut();
                let token = native_spawn_for_test(
                    STRATEGY_ONE_FOR_ONE,
                    3,
                    5_000_000_000,
                    config.cast(),
                    Some(drop_config),
                    children.as_ptr(),
                    children.len(),
                    &raw mut fault,
                );
                if fail || malformed_order {
                    assert_eq!(
                        token,
                        crate::lifetime::local_handles::HewLocalPidId::INVALID
                    );
                    assert_eq!(
                        *CALLS.lock().unwrap(),
                        if malformed_order { vec![] } else { vec![1] }
                    );
                    assert!(!fault.is_null());
                    crate::fault::hew_fault_drop(fault);
                } else {
                    assert!(fault.is_null());
                    assert_eq!(*CALLS.lock().unwrap(), vec![1, 0]);
                    let pin =
                        crate::lifetime::local_handles::pin_current_supervisor(token).unwrap();
                    let sup = pin.supervisor();
                    drop(pin);
                    hew_supervisor_stop(sup);
                }
            }
            assert_eq!(DROPS.load(Ordering::SeqCst), 1);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn invalid_set_size_releases_config_without_spawning() {
        use super::{native_spawn_for_test, HewNativeChildSpec};
        static DROPS: AtomicUsize = AtomicUsize::new(0);
        static SPAWNS: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn drop_config(_config: *mut c_void) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C-unwind" fn spawn_child(
            _owner: crate::lifetime::local_handles::HewLocalPidId,
            _config: *const c_void,
            result: *mut crate::lifetime::local_handles::HewLocalPidId,
            _fault: *mut *mut crate::fault::HewFault,
            state: *mut crate::coro_state::HewCoroState,
        ) -> *mut c_void {
            let token = {
                SPAWNS.fetch_add(1, Ordering::SeqCst);
                crate::lifetime::local_handles::HewLocalPidId::INVALID
            };
            // SAFETY: the invocation owns its output and completion slots.
            unsafe {
                *result = token;
                crate::coro_state::hew_coro_state_finish(state, 0);
            }
            std::ptr::null_mut()
        }
        let _runtime = crate::runtime_test_guard();
        DROPS.store(0, Ordering::SeqCst);
        SPAWNS.store(0, Ordering::SeqCst);
        let mut child = HewNativeChildSpec {
            restart_policy: 0,
            role_kind: super::ROLE_KIND_SET,
            spawn: Some(spawn_child),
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
        let largest = i64::from(i32::MAX);
        child.initial_count = largest;
        child.unbounded = 1;
        assert!(child.valid_size());
        for (index, (count, max, unbounded)) in [
            (-1, 4, 0),
            (5, 4, 0),
            (1, 0, 0),
            (1, -1, 0),
            (1, largest + 1, 0),
            (largest + 1, 0, 1),
            (i64::MAX, 0, 1),
            (1, 4, 1),
        ]
        .into_iter()
        .enumerate()
        {
            child.initial_count = count;
            child.member_max = max;
            child.unbounded = unbounded;
            // SAFETY: native spawn adopts this allocation and the valid descriptor;
            // the local fault slot is initially empty and consumed below.
            unsafe {
                let config = crate::mem::buf_try_alloc(1).cast::<c_void>();
                assert!(!config.is_null());
                let mut fault = ptr::null_mut();
                let token = native_spawn_for_test(
                    STRATEGY_ONE_FOR_ONE,
                    3,
                    5_000_000_000,
                    config,
                    Some(drop_config),
                    &raw const child,
                    1,
                    &raw mut fault,
                );
                assert_eq!(
                    token,
                    crate::lifetime::local_handles::HewLocalPidId::INVALID
                );
                assert!(!fault.is_null());
                assert_eq!((*fault).code(), crate::internal::types::HEW_TRAP_USER_PANIC);
                drop(Box::from_raw(fault));
            }
            assert_eq!(DROPS.load(Ordering::SeqCst), index + 1);
            assert_eq!(SPAWNS.load(Ordering::SeqCst), 0);
        }
    }

    #[test]
    fn release_unadopted_config_handle_null() {
        static DROPS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        unsafe extern "C" fn drop_cfg(_p: *mut c_void) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }

        // SAFETY: null config must not call drop_fn; null fault must not be written.
        unsafe {
            DROPS.store(0, Ordering::SeqCst);
            super::release_unadopted_config(ptr::null_mut(), Some(drop_cfg));
            assert_eq!(DROPS.load(Ordering::SeqCst), 0);
        }
    }
}
