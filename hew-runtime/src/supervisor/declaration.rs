//! Native supervisor declarations and projection of stable roles.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::supervision::{Event, RoleIx};
use std::collections::BTreeMap;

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

    /// Both zero, or a positive initial delay no larger than the maximum.
    pub(crate) const fn valid_backoff(&self) -> bool {
        (self.backoff_initial_ns == 0 && self.backoff_maximum_ns == 0)
            || (self.backoff_initial_ns > 0 && self.backoff_maximum_ns >= self.backoff_initial_ns)
    }

    /// The role as its supervisor's tree knows it, `declaration` being its
    /// place among the declarations. Every member of a set shares that and its
    /// place in start order.
    pub(super) fn declared(&self, declaration: usize) -> crate::supervision::Declared {
        let backoff = (self.backoff_initial_ns > 0).then(|| {
            crate::supervision::Backoff::new(
                self.backoff_initial_ns.cast_unsigned(),
                self.backoff_maximum_ns.cast_unsigned(),
            )
        });
        let set = self.role_kind == ROLE_KIND_SET;
        crate::supervision::Declared {
            returns: returns(self.restart_policy, set),
            declaration: u32::try_from(declaration).expect("a declaration index fits"),
            set,
            start: self.startup_rank,
            backoff,
            background: self.is_background(),
        }
    }

    /// Whether this child's actor type is `#[background]`.
    pub(super) fn is_background(&self) -> bool {
        self.dispatch
            .is_some_and(|dispatch| crate::actor_names::is_background(dispatch as usize))
    }
}

/// Give one child its slot. Its tree hears of the role from the caller.
fn register_native_child(
    book: &RoleBook,
    s: &mut SupervisorRoster,
    child: &HewNativeChildSpec,
    member: Option<(usize, u64)>,
) -> Option<usize> {
    if child.stop_ns < -1 {
        return None;
    }
    let identity = s.last_identity.checked_add(1)?;
    let role = RoleIx(identity);
    let index = if child.role_kind == ROLE_KIND_SUPERVISOR {
        s.nested.push(NestedRole {
            token: HewLocalPidId::INVALID,
            spec: SupervisorChildSpec {
                spawn: child.spawn?,
                config: s.config_buf.cast_const(),
                identity,
                stop_ns: child.stop_ns,
                spent: false,
            },
        });
        book.declare(true, role_book::RoleState::new(role)) as usize
    } else {
        let vacated = member.and_then(|(declaration, _)| s.declarations[declaration].vacant.pop());
        let index = vacated.unwrap_or(s.children.len());
        i32::try_from(index).ok()?;
        let mut spec = InternalChildSpec {
            identity,
            spent: false,
            name: ptr::null_mut(),
            crashes: 0,
            restart_policy: child.restart_policy,
            stop_ns: child.stop_ns,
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
        let state = role_book::RoleState::new(role);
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
        }
        index
    };
    s.last_identity = identity;
    Some(index)
}

/// One position in the restart strategy.
pub(super) struct NativeDeclaration {
    pub(super) spec: HewNativeChildSpec,
    _name: Option<std::ffi::CString>,
    /// The slot of each role by its identity, which is the order they started
    /// in, even when other declarations start between members.
    pub(super) slots: BTreeMap<u64, usize>,
    pub(super) reserved: i64,
    next_member: u64,
    // Retired slots can be reused within this declaration.
    vacant: Vec<usize>,
}

impl SupervisorRoster {
    /// The identities in start order. A set occupies its declaration's rank
    /// even when members were admitted later. Teardown consumes the reverse of
    /// this same order.
    pub(super) fn native_startup_order(&self) -> Vec<u64> {
        let mut order = self.declarations.iter().collect::<Vec<_>>();
        order.sort_unstable_by_key(|entry| entry.spec.startup_rank);
        let identities = order.into_iter().flat_map(|entry| entry.slots.keys());
        identities.copied().collect()
    }

    /// Remove a spent member from the live roster and release its replay
    /// configuration after unlocking. A stable role keeps its terminal ruling.
    pub(super) fn retire_member(&mut self, slot: usize) -> Option<Arc<member::MemberConfig>> {
        let spec = &mut self.child_specs[slot];
        let declaration = &mut self.declarations[spec.member?];
        spec.native_spawn.take()?;
        declaration.slots.remove(&spec.identity);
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
        let identity = self.last_identity;
        self.declarations[declaration].slots.insert(identity, slot);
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
            slots: BTreeMap::new(),
            reserved: 0,
            next_member: 0,
            vacant: Vec::new(),
        };
        if child.role_kind != ROLE_KIND_SET {
            let index = register_native_child(book, roster, child, None)?;
            entry.slots.insert(roster.last_identity, index);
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

/// Release a supervisor's or a member's arguments. They left the account of the
/// code that started it ([`crate::owned_value_budget::actor`]), so the release
/// belongs to no account either, whichever actor's turn it runs on.
pub(super) unsafe fn release_config(
    config: *mut c_void,
    config_drop: Option<unsafe extern "C" fn(*mut c_void)>,
) {
    if !config.is_null() {
        if let Some(drop_fn) = config_drop {
            // SAFETY: the caller still owns the unadopted config and its fields.
            crate::owned_value_budget::with_value_owner(&None, || unsafe { drop_fn(config) });
        }
        // SAFETY: generated construction allocated this buffer with buf_malloc.
        unsafe { crate::mem::buf_free(config) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Take a constructed child into the role `berth` names, whichever way that
/// role came to need one; `event` reports it. The caller carries out the
/// orders once it has let the child run.
pub(super) fn install(
    sup: &HewSupervisor,
    berth: Berth,
    token: HewLocalPidId,
    event: impl FnOnce(crate::supervision::Occupant) -> Event,
) -> Orders {
    let mut roster = sup.roster.lock_or_recover();
    seat::install(sup, &mut roster, berth, token, |occupant| {
        sup.book.tree.apply(event(occupant))
    })
}

/// `role` does not come back: nothing is built for it again, and a set gives
/// its member's slot back.
pub(super) fn spend(sup: &HewSupervisor, role: RoleIx) {
    let replay = {
        let mut roster = sup.roster.lock_or_recover();
        match sup.book.slot_of(role) {
            Some(slot) if slot.nested => {
                roster.nested[slot.index as usize].spec.spent = true;
                None
            }
            Some(slot) => {
                roster.child_specs[slot.index as usize].spent = true;
                roster.retire_member(slot.index as usize)
            }
            None => None,
        }
    };
    drop(replay);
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

/// Tell the tree of `sup` of every role registered so far.
pub(super) fn declare_roles(sup: &HewSupervisor) {
    let roles: Vec<_> = {
        let roster = sup.roster.lock_or_recover();
        roster
            .declarations
            .iter()
            .enumerate()
            .flat_map(|(declaration, entry)| {
                let declared = entry.spec.declared(declaration);
                let roles = entry.slots.keys();
                roles.map(move |identity| (RoleIx(*identity), declared.clone()))
            })
            .collect()
    };
    if let Some((parent, seat)) = sup
        .completion
        .seat
        .get()
        .and_then(|seat| Some((seat.control()?, seat)))
    {
        let made = crate::lifetime::local_handles::RoleOwner {
            token: sup.local_pid_id,
            book: Arc::clone(&sup.book),
        };
        parent.book().link(seat.slot, made);
    }
    for (role, declared) in roles {
        sup.book.tree.report(Event::Declared {
            node: sup.book.node,
            role,
            declared,
        });
    }
}

/// Request the end of the nested supervisor role `slot` under `owner`,
/// addressed to the role (spec 5.10.3, rule 5).
pub extern "C" fn hew_supervisor_native_role_request(
    owner: crate::lifetime::local_handles::HewLocalPidId,
    slot: u32,
    terminate: c_int,
) {
    let request = if terminate != 0 {
        crate::supervision::Request::Terminate
    } else {
        crate::supervision::Request::Stop
    };
    super::role::role_request(owner, role_book::Slot::nested(slot), request);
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
    roster
        .nested
        .get(slot as usize)
        .map(|nested| nested.token)
        .filter(|token| *token != HewLocalPidId::INVALID)
}

#[allow(
    unused_unsafe,
    reason = "test-owned raw supervisors often group several unsafe operations"
)]
#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use std::sync::atomic::AtomicUsize;

    use super::*;
    use crate::supervisor::test_tree::noop_child_dispatch;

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
                // SAFETY: nothing else reads the fresh actor yet.
                unsafe { crate::supervisor::test_tree::make_native(actor) };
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
                // SAFETY: nothing else reads the fresh actor yet.
                unsafe { crate::supervisor::test_tree::make_native(actor) };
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
    fn release_config_accepts_null() {
        static DROPS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        unsafe extern "C" fn drop_cfg(_p: *mut c_void) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }

        // SAFETY: null config must not call drop_fn; null fault must not be written.
        unsafe {
            DROPS.store(0, Ordering::SeqCst);
            super::release_config(ptr::null_mut(), Some(drop_cfg));
            assert_eq!(DROPS.load(Ordering::SeqCst), 0);
        }
    }
}
