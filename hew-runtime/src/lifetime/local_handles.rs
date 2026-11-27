//! Stable identities for process-local actor and supervisor handles.

use rustc_hash::FxHashMap;
use std::cell::Cell;
use std::collections::HashMap;
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, PoisonError};
use std::time::{Duration, Instant};

use crate::lifetime::PoisonSafe;
use crate::runtime_id::RuntimeId;
use crate::util::MutexExt;

/// One-word semantic identity carried by an in-language actor handle.
///
/// Zero is reserved as the invalid/`None` niche. A direct actor token is its
/// incarnation's serial under [`Self::ACTOR_TAG`], so it names the same
/// identity slot as the actor id and is never issued twice in a process
/// (`live_actors`). Supervisor, role and import identities come from one
/// process-global counter below the tag and are never reset or reused.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub struct HewLocalPidId(usize);

impl HewLocalPidId {
    /// Invalid handle value and the scalar niche used by an `Option`-wrapped actor handle.
    pub const INVALID: Self = Self(0);

    /// High bit marking a direct actor token.
    const ACTOR_TAG: usize = 1 << (usize::BITS - 1);

    /// The direct token of the actor incarnation with this serial.
    pub(crate) fn for_actor_serial(serial: u64) -> Self {
        let serial = usize::try_from(serial).expect("actor serials fit one token word");
        debug_assert_eq!(serial & Self::ACTOR_TAG, 0);
        Self(Self::ACTOR_TAG | serial)
    }

    /// The actor serial a direct token carries.
    pub(crate) fn actor_serial(self) -> Option<u64> {
        (self.0 & Self::ACTOR_TAG != 0).then_some((self.0 & !Self::ACTOR_TAG) as u64)
    }

    /// Return the target-word representation used by the runtime ABI.
    #[must_use]
    pub const fn as_usize(self) -> usize {
        self.0
    }
}

impl From<HewLocalPidId> for usize {
    fn from(value: HewLocalPidId) -> Self {
        value.as_usize()
    }
}

/// The next process-wide supervisor, role or import identity. This authority
/// deliberately outlives every `RuntimeInner`: cleanup and session reset must
/// not create an ABA opportunity by restarting the sequence.
static NEXT_LOCAL_PID_ID: AtomicUsize = AtomicUsize::new(1);

fn allocate_from(next: &AtomicUsize) -> Option<HewLocalPidId> {
    let mut candidate = next.load(Ordering::Relaxed);
    loop {
        if candidate == 0 || candidate >= HewLocalPidId::ACTOR_TAG {
            return None;
        }
        let successor = candidate.checked_add(1)?;
        match next.compare_exchange_weak(candidate, successor, Ordering::Relaxed, Ordering::Relaxed)
        {
            Ok(_) => return Some(HewLocalPidId(candidate)),
            Err(observed) => candidate = observed,
        }
    }
}

fn allocate() -> Option<HewLocalPidId> {
    allocate_from(&NEXT_LOCAL_PID_ID)
}

/// Semantic target behind one local handle identity.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Route {
    Supervisor {
        runtime_id: RuntimeId,
        control_id: HewLocalPidId,
    },
    /// Scalar provenance remains after the allocation is reclaimed, so a
    /// stopped supervisor's declared roles retain distinct identities.
    RetiredSupervisor { runtime_id: RuntimeId },
}

#[derive(Debug, Eq, PartialEq)]
pub(crate) enum LocalHandleError {
    Exhausted,
    ShuttingDown,
    SupervisorAlreadyRegistered,
    IdentityCollision,
    PublicationAlreadyUsed,
}

/// The current target selected by `link` or `monitor` through a local handle.
/// A role keeps its stable token when no child incarnation currently occupies
/// the slot; when occupied, the pair preserves the full identity across the
/// later actor pin.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ObservedActorTarget {
    Actor(u64),
    Role {
        token: HewLocalPidId,
        incarnation: Option<(u64, u64)>,
    },
}

#[derive(Default)]
struct LocalHandleState {
    routes: FxHashMap<HewLocalPidId, Route>,
    controls: HashMap<HewLocalPidId, Arc<SupervisorControl>>,
    supervisor_tokens: HashMap<usize, HewLocalPidId>,
    supervisor_roles: HashMap<HewLocalPidId, SupervisorRole>,
    supervisor_role_tokens: HashMap<(HewLocalPidId, u32, SupervisorRoleKind), HewLocalPidId>,
    imports: crate::platform::host_io::ImportedActorRegistry,
}

/// The disjoint declared child rosters share one canonical role-token table.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum SupervisorRoleKind {
    Actor,
    Supervisor,
}

/// A stable declared role, independent of its current occupant.
#[derive(Clone, Copy)]
struct SupervisorRole {
    kind: SupervisorRoleKind,
    root: HewLocalPidId,
    owner: HewLocalPidId,
    slot: u32,
}

use super::pin_state::PinState;

/// Stable liveness authority for one supervisor allocation.
///
/// The high state bit closes admission; the remaining bits count operations
/// that may dereference the allocation. Reclamation starts only after the
/// direct route is retired and this count drains to zero.
type RoleWaitTargets = (
    Vec<Option<crate::actor_native::NativeWaitTarget>>,
    Vec<Option<crate::actor_native::NativeWaitTarget>>,
);

struct SupervisorStopConstraint {
    parent: Arc<SupervisorControl>,
    deadline_ms: Option<u64>,
}

/// What a stop learned when it raced for a supervisor's teardown authority.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TeardownClaim {
    /// This stop owns teardown and the allocation.
    Won,
    /// A live owner holds teardown and may free the allocation at any time.
    /// The losing stop must not touch it.
    Held,
    /// The owner handed the live allocation back to canonical cleanup as a
    /// root and kept its claim. A stop that took that root must restore it.
    HandedBack,
}

pub(crate) struct SupervisorControl {
    supervisor_addr: usize,
    direct_id: HewLocalPidId,
    runtime_id: RuntimeId,
    pins: PinState,
    /// The claimed teardown owner gave the live allocation back to canonical
    /// cleanup as a root and kept its claim. A losing stop reads this through
    /// its control reference, never through the allocation.
    handed_back: AtomicBool,
    /// Forceful request remains reachable after the direct route closes so a
    /// terminate can escalate an in-progress graceful supervisor stop.
    terminate_requested: AtomicBool,
    stop_constraint: Mutex<Option<SupervisorStopConstraint>>,
    completion: Arc<crate::actor_native::NativeActorCompletion>,
    role_wait_targets: Mutex<Option<RoleWaitTargets>>,
    parent_stop_notification: Mutex<Option<(HewLocalPidId, u32)>>,
    drain_mutex: Mutex<()>,
    drained: Condvar,
}

impl SupervisorControl {
    fn new(
        supervisor: *mut crate::supervisor::HewSupervisor,
        direct_id: HewLocalPidId,
        runtime_id: RuntimeId,
    ) -> Self {
        Self {
            supervisor_addr: supervisor as usize,
            direct_id,
            runtime_id,
            pins: PinState::new(),
            handed_back: AtomicBool::new(false),
            terminate_requested: AtomicBool::new(false),
            stop_constraint: Mutex::new(None),
            completion: Arc::default(),
            role_wait_targets: Mutex::new(None),
            parent_stop_notification: Mutex::new(None),
            drain_mutex: Mutex::new(()),
            drained: Condvar::new(),
        }
    }

    pub(crate) fn request_terminate(&self) {
        self.terminate_requested.store(true, Ordering::Release);
    }

    pub(crate) fn terminating(&self) -> bool {
        self.remaining_stop_ms() == Some(0)
    }

    /// The parent retains a stable control, rather than a raw subtree pointer,
    /// until descendant cleanup finishes. Each subtree shares its ancestor's
    /// absolute stop deadline; visiting another child cannot reset the budget.
    pub(crate) fn inherit_stop_deadline(&self, parent: Arc<Self>, stop_ns: i64) {
        let deadline_ms = (stop_ns >= 0).then(|| {
            // SAFETY: the runtime clock has no pointer arguments.
            unsafe { crate::clock::hew_now_ms() }
                .saturating_add(stop_ns.cast_unsigned().div_ceil(1_000_000))
        });
        *self.stop_constraint.lock_or_recover() = Some(SupervisorStopConstraint {
            parent,
            deadline_ms,
        });
    }

    pub(crate) fn remaining_stop_ms(&self) -> Option<u64> {
        if self.terminate_requested.load(Ordering::Acquire) {
            return Some(0);
        }
        let constraint = self.stop_constraint.lock_or_recover();
        let constraint = constraint.as_ref()?;
        let inherited = constraint.parent.remaining_stop_ms();
        // SAFETY: the runtime clock has no pointer arguments.
        let local = constraint
            .deadline_ms
            .map(|deadline| deadline.saturating_sub(unsafe { crate::clock::hew_now_ms() }));
        match (local, inherited) {
            (Some(local), Some(inherited)) => Some(local.min(inherited)),
            (local, inherited) => local.or(inherited),
        }
    }

    pub(crate) fn finish_terminal(&self) {
        #[cfg(not(target_arch = "wasm32"))]
        crate::hew_node::retire_current_role_names(self.direct_id);
        let parent = self
            .parent_stop_notification
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some((parent, slot)) = parent {
            crate::supervisor::notify_child_supervisor_stopped(parent, slot, self.direct_id);
        }
        self.completion.finish(0);
    }

    pub(crate) fn notify_parent_on_stop(&self, parent: HewLocalPidId, slot: u32) {
        *self
            .parent_stop_notification
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some((parent, slot));
    }

    pub(crate) fn retain_role_wait_targets(
        &self,
        targets: (
            Vec<Option<crate::actor_native::NativeWaitTarget>>,
            Vec<Option<crate::actor_native::NativeWaitTarget>>,
        ),
    ) {
        let mut snapshot = self
            .role_wait_targets
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        // Every caller cancels publishers before capture and retains an owner
        // pin. Teardown cannot extract a child until those pins drain, so
        // concurrent captures select the same final roster incarnations.
        if snapshot.is_none() {
            *snapshot = Some(targets);
        }
    }

    pub(crate) fn role_wait_target(
        &self,
        slot: u32,
        supervisor: bool,
    ) -> Option<crate::actor_native::NativeWaitTarget> {
        let snapshot = self
            .role_wait_targets
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let (actors, nested) = snapshot.as_ref()?;
        let roles = if supervisor { nested } else { actors };
        roles.get(slot as usize)?.clone()
    }

    pub(crate) fn supervisor(&self) -> *mut crate::supervisor::HewSupervisor {
        self.supervisor_addr as *mut crate::supervisor::HewSupervisor
    }

    pub(crate) fn direct_id(&self) -> HewLocalPidId {
        self.direct_id
    }

    pub(crate) fn runtime_id(&self) -> RuntimeId {
        self.runtime_id
    }

    pub(crate) fn try_pin(self: &Arc<Self>) -> Option<SupervisorPin> {
        self.pins.try_pin().then(|| SupervisorPin(Arc::clone(self)))
    }

    /// Claim the exact-once destructor authority for this allocation.
    pub(crate) fn claim_teardown(&self) -> TeardownClaim {
        if self.pins.claim_teardown() {
            TeardownClaim::Won
        } else if self.handed_back.load(Ordering::Acquire) {
            TeardownClaim::HandedBack
        } else {
            TeardownClaim::Held
        }
    }

    /// Record that the claimed owner restored the allocation as a cleanup
    /// root and keeps its claim until canonical cleanup reclaims it.
    pub(crate) fn hand_teardown_back(&self) {
        self.handed_back.store(true, Ordering::Release);
    }

    /// Roll back a claimed teardown after a failed ownership handoff.
    pub(crate) fn release_teardown(&self) {
        self.handed_back.store(false, Ordering::Release);
        self.pins.release_teardown();
    }

    #[cfg(test)]
    pub(crate) fn teardown_is_claimed(&self) -> bool {
        self.pins.teardown_is_claimed()
    }

    /// Whether stable access is closed and every admitted operation drained.
    pub(crate) fn is_closed_and_drained(&self) -> bool {
        self.pins.is_closed_and_drained()
    }

    /// Close new admission. Returns true only to the linearization winner.
    pub(crate) fn begin_close(&self) -> bool {
        self.pins.begin_close()
    }

    pub(crate) fn wait_for_pins(&self, timeout: Duration) -> bool {
        let deadline = Instant::now().checked_add(timeout);
        let mut guard = self
            .drain_mutex
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        loop {
            if !self.pins.has_pins() {
                return true;
            }
            let Some(deadline) = deadline else {
                return false;
            };
            let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
                return false;
            };
            if crate::driver::active() {
                drop(guard);
                crate::driver::step();
                guard = self
                    .drain_mutex
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner);
                continue;
            }
            let (next, result) = self
                .drained
                .wait_timeout(guard, remaining)
                .unwrap_or_else(PoisonError::into_inner);
            guard = next;
            if result.timed_out() && self.pins.has_pins() {
                return false;
            }
        }
    }
}

pub(crate) struct SupervisorPin(Arc<SupervisorControl>);

impl SupervisorPin {
    pub(crate) fn supervisor(&self) -> *mut crate::supervisor::HewSupervisor {
        self.0.supervisor()
    }

    pub(crate) fn control(&self) -> Arc<SupervisorControl> {
        Arc::clone(&self.0)
    }
}

impl Drop for SupervisorPin {
    fn drop(&mut self) {
        if self.0.pins.release_pin() {
            let _guard = self
                .0
                .drain_mutex
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            self.0.drained.notify_all();
        }
    }
}

/// Runtime-owned semantic route authority for local handle values.
///
/// The registry stores IDs only, never actor pointers. Callers copy a route,
/// release this lock, then resolve and pin the `ActorId` through `LiveActors`.
pub(crate) struct LocalHandles {
    state: PoisonSafe<LocalHandleState>,
    #[cfg(not(target_arch = "wasm32"))]
    import_count: AtomicUsize,
    publication_gate: PublicationGate,
    supervisor_teardown_gate: SupervisorTeardownGate,
    #[cfg(test)]
    admission_hook: Mutex<AdmissionHook>,
    #[cfg(all(test, not(target_arch = "wasm32")))]
    supervisor_teardown_drain_hook: Mutex<AdmissionHook>,
}

struct PublicationGate {
    state: Mutex<PublicationGateState>,
    idle: Condvar,
}

struct PublicationGateState {
    accepting: bool,
    in_flight: usize,
}

struct SupervisorTeardownGate {
    state: Mutex<SupervisorTeardownGateState>,
    idle: Condvar,
}

struct SupervisorTeardownGateState {
    accepting: bool,
    in_flight: usize,
}

/// One destructor owner that remains visible after its access pin and shutdown
/// root are released. Runtime cleanup closes admission and drains these leases
/// before it can reclaim actors, controls, or the owning `RuntimeInner`.
#[derive(Clone)]
pub(crate) struct SupervisorTeardownLease {
    _owner: Arc<SupervisorTeardownOwner>,
}

struct SupervisorTeardownOwner {
    handles: *const LocalHandles,
}

// SAFETY: runtime cleanup cannot drop `LocalHandles` until every lease has
// released itself through the gate. The pointed-to authority therefore outlives
// a lease moved to a deferred destructor thread.
unsafe impl Send for SupervisorTeardownOwner {}
// SAFETY: the owner only uses the pointed-to gate through its internally
// synchronized mutex and condvar, under the same cleanup lifetime guarantee.
unsafe impl Sync for SupervisorTeardownOwner {}

impl Drop for SupervisorTeardownOwner {
    fn drop(&mut self) {
        // SAFETY: the cleanup drain described above keeps the authority live.
        let handles = unsafe { &*self.handles };
        let mut state = handles
            .supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        state.in_flight = state
            .in_flight
            .checked_sub(1)
            .expect("supervisor teardown count underflow");
        if state.in_flight == 0 {
            handles.supervisor_teardown_gate.idle.notify_all();
        }
    }
}

#[cfg(test)]
type AdmissionHook = Option<(
    std::sync::Arc<std::sync::Barrier>,
    std::sync::Arc<std::sync::Barrier>,
)>;

/// In-flight handle-publication lease. Shutdown waits for every lease to drop
/// before draining actors or supervisors, so neither kind can be published
/// across the cleanup admission boundary.
pub(crate) struct LocalHandlePublication<'a> {
    handles: &'a LocalHandles,
    registered: Cell<bool>,
}

impl Drop for LocalHandlePublication<'_> {
    fn drop(&mut self) {
        let mut state = self
            .handles
            .publication_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        state.in_flight = state
            .in_flight
            .checked_sub(1)
            .expect("local handle publication count underflow");
        if state.in_flight == 0 {
            self.handles.publication_gate.idle.notify_all();
        }
    }
}

impl LocalHandles {
    pub(crate) fn new() -> Self {
        Self {
            state: PoisonSafe::new(LocalHandleState::default()),
            #[cfg(not(target_arch = "wasm32"))]
            import_count: AtomicUsize::new(0),
            publication_gate: PublicationGate {
                state: Mutex::new(PublicationGateState {
                    accepting: true,
                    in_flight: 0,
                }),
                idle: Condvar::new(),
            },
            supervisor_teardown_gate: SupervisorTeardownGate {
                state: Mutex::new(SupervisorTeardownGateState {
                    accepting: true,
                    in_flight: 0,
                }),
                idle: Condvar::new(),
            },
            #[cfg(test)]
            admission_hook: Mutex::new(None),
            #[cfg(all(test, not(target_arch = "wasm32")))]
            supervisor_teardown_drain_hook: Mutex::new(None),
        }
    }

    pub(crate) fn begin_publication(&self) -> Result<LocalHandlePublication<'_>, LocalHandleError> {
        #[cfg(test)]
        self.run_admission_hook();
        let mut state = self
            .publication_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if !state.accepting {
            return Err(LocalHandleError::ShuttingDown);
        }
        state.in_flight = state
            .in_flight
            .checked_add(1)
            .ok_or(LocalHandleError::Exhausted)?;
        Ok(LocalHandlePublication {
            handles: self,
            registered: Cell::new(false),
        })
    }

    pub(crate) fn begin_shutdown(&self) {
        let mut state = self
            .publication_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        state.accepting = false;
        while state.in_flight != 0 {
            state = self
                .publication_gate
                .idle
                .wait(state)
                .unwrap_or_else(PoisonError::into_inner);
        }
    }

    pub(crate) fn begin_supervisor_teardown(&self) -> Option<SupervisorTeardownLease> {
        let mut state = self
            .supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if !state.accepting {
            return None;
        }
        state.in_flight = state.in_flight.checked_add(1)?;
        Some(SupervisorTeardownLease {
            _owner: Arc::new(SupervisorTeardownOwner {
                handles: ptr::from_ref(self),
            }),
        })
    }

    pub(crate) fn close_supervisor_teardown_admission(&self) {
        self.supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .accepting = false;
    }

    pub(crate) fn wait_for_supervisor_teardowns(&self, timeout: Duration) -> bool {
        let deadline = Instant::now().checked_add(timeout);
        let mut state = self
            .supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        #[cfg(all(test, not(target_arch = "wasm32")))]
        if state.in_flight != 0 {
            drop(state);
            self.run_supervisor_teardown_drain_hook();
            state = self
                .supervisor_teardown_gate
                .state
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
        }
        while state.in_flight != 0 {
            let Some(deadline) = deadline else {
                return false;
            };
            let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
                return false;
            };
            if crate::driver::active() {
                drop(state);
                crate::driver::step();
                state = self
                    .supervisor_teardown_gate
                    .state
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner);
                continue;
            }
            let (next, result) = self
                .supervisor_teardown_gate
                .idle
                .wait_timeout(state, remaining)
                .unwrap_or_else(PoisonError::into_inner);
            state = next;
            if result.timed_out() && state.in_flight != 0 {
                return false;
            }
        }
        true
    }

    #[cfg(test)]
    fn reopen_after_shutdown(&self) {
        let mut state = self
            .publication_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        assert_eq!(state.in_flight, 0);
        state.accepting = true;
    }

    #[cfg(test)]
    fn run_admission_hook(&self) {
        let hook = self
            .admission_hook
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone();
        if let Some((entered, release)) = hook {
            entered.wait();
            release.wait();
        }
    }

    #[cfg(all(test, not(target_arch = "wasm32")))]
    fn run_supervisor_teardown_drain_hook(&self) {
        let hook = self
            .supervisor_teardown_drain_hook
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some((entered, release)) = hook {
            entered.wait();
            release.wait();
        }
    }

    #[cfg(test)]
    fn install_admission_hook(
        &self,
        entered: std::sync::Arc<std::sync::Barrier>,
        release: std::sync::Arc<std::sync::Barrier>,
    ) {
        *self
            .admission_hook
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some((entered, release));
    }

    #[cfg(all(test, not(target_arch = "wasm32")))]
    fn install_supervisor_teardown_drain_hook(
        &self,
        entered: std::sync::Arc<std::sync::Barrier>,
        release: std::sync::Arc<std::sync::Barrier>,
    ) {
        *self
            .supervisor_teardown_drain_hook
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some((entered, release));
    }

    fn register_supervisor_reserved(
        &self,
        runtime_id: RuntimeId,
        supervisor: *mut crate::supervisor::HewSupervisor,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        let supervisor_addr = supervisor as usize;
        self.state.access(|state| {
            if state.supervisor_tokens.contains_key(&supervisor_addr) {
                return Err(LocalHandleError::SupervisorAlreadyRegistered);
            }
            let token = allocate().ok_or(LocalHandleError::Exhausted)?;
            let control = Arc::new(SupervisorControl::new(supervisor, token, runtime_id));
            match state.routes.entry(token) {
                std::collections::hash_map::Entry::Vacant(entry) => {
                    entry.insert(Route::Supervisor {
                        runtime_id,
                        control_id: token,
                    });
                }
                std::collections::hash_map::Entry::Occupied(_) => {
                    return Err(LocalHandleError::IdentityCollision);
                }
            }
            state.controls.insert(token, control);
            state.supervisor_tokens.insert(supervisor_addr, token);
            Ok(token)
        })
    }

    pub(crate) fn pin_supervisor(
        &self,
        runtime_id: RuntimeId,
        token: HewLocalPidId,
    ) -> Option<SupervisorPin> {
        let (root, path) = self.state.access(|state| {
            let mut current = token;
            let mut path = Vec::new();
            while let Some(role) = state.supervisor_roles.get(&current) {
                if role.kind != SupervisorRoleKind::Supervisor {
                    return (HewLocalPidId::INVALID, Vec::new());
                }
                path.push(role.slot);
                current = role.owner;
            }
            (current, path)
        });
        let mut pin = self.pin_direct_supervisor(runtime_id, root)?;
        for slot in path.into_iter().rev() {
            let child = crate::supervisor::nested_child_token(pin.supervisor(), slot)?;
            let child_pin = self.pin_direct_supervisor(runtime_id, child)?;
            pin = child_pin;
        }
        Some(pin)
    }

    fn pin_direct_supervisor(
        &self,
        runtime_id: RuntimeId,
        token: HewLocalPidId,
    ) -> Option<SupervisorPin> {
        let control = self.state.access(|state| match state.routes.get(&token) {
            Some(Route::Supervisor {
                runtime_id: owner,
                control_id,
            }) if *owner == runtime_id && *control_id == token => {
                state.controls.get(control_id).cloned()
            }
            _ => None,
        })?;
        control.try_pin()
    }

    fn supervisor_role_owner(
        &self,
        runtime_id: RuntimeId,
        owner: HewLocalPidId,
        slot: u32,
        kind: SupervisorRoleKind,
    ) -> Option<HewLocalPidId> {
        self.state.access(|state| {
            let root = state
                .supervisor_roles
                .get(&owner)
                .map_or(owner, |role| role.root);
            match state.routes.get(&root)? {
                Route::Supervisor {
                    runtime_id: owner_runtime,
                    ..
                }
                | Route::RetiredSupervisor {
                    runtime_id: owner_runtime,
                } if *owner_runtime == runtime_id => {}
                _ => return None,
            }
            if let Some(token) = state.supervisor_role_tokens.get(&(owner, slot, kind)) {
                return Some(*token);
            }
            let token = allocate()?;
            state.supervisor_roles.insert(
                token,
                SupervisorRole {
                    kind,
                    root,
                    owner,
                    slot,
                },
            );
            state
                .supervisor_role_tokens
                .insert((owner, slot, kind), token);
            Some(token)
        })
    }

    fn actor_role_owner_slot(
        &self,
        runtime_id: RuntimeId,
        token: HewLocalPidId,
    ) -> Option<(HewLocalPidId, u32, SupervisorRoleKind)> {
        self.state.access(|state| {
            let role = state.supervisor_roles.get(&token)?;
            match state.routes.get(&role.root)? {
                Route::Supervisor {
                    runtime_id: owner_runtime,
                    ..
                }
                | Route::RetiredSupervisor {
                    runtime_id: owner_runtime,
                } if *owner_runtime == runtime_id => Some((role.owner, role.slot, role.kind)),
                _ => None,
            }
        })
    }

    pub(crate) fn supervisor_control_for_raw(
        &self,
        token: HewLocalPidId,
        supervisor: *mut crate::supervisor::HewSupervisor,
    ) -> Option<Arc<SupervisorControl>> {
        self.state.access(|state| {
            let control = state.controls.get(&token)?;
            (control.supervisor() == supervisor).then(|| Arc::clone(control))
        })
    }

    pub(crate) fn retire_supervisor_route(&self, control: &SupervisorControl) {
        self.state.access(|state| {
            if matches!(
                state.routes.get(&control.direct_id()),
                Some(Route::Supervisor { runtime_id, control_id })
                    if *runtime_id == control.runtime_id()
                        && *control_id == control.direct_id()
            ) {
                state.routes.insert(
                    control.direct_id(),
                    Route::RetiredSupervisor {
                        runtime_id: control.runtime_id(),
                    },
                );
            }
            if state.supervisor_tokens.get(&control.supervisor_addr) == Some(&control.direct_id()) {
                state.supervisor_tokens.remove(&control.supervisor_addr);
            }
        });
    }

    pub(crate) fn remove_supervisor_control(&self, control: &SupervisorControl) {
        self.state.access(|state| {
            let matches = state
                .controls
                .get(&control.direct_id())
                .is_some_and(|stored| ptr::eq(stored.as_ref(), control));
            if matches {
                state.controls.remove(&control.direct_id());
                // Canonical role keys retain scalar identity until this runtime
                // ends. They own no supervisor allocation or completion state.
            }
        });
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn close_supervisors_for_cleanup(&self, timeout: Duration) -> bool {
        let controls = self
            .state
            .access(|state| state.controls.values().cloned().collect::<Vec<_>>());
        for control in &controls {
            control.begin_close();
            self.retire_supervisor_route(control);
        }
        controls
            .iter()
            .all(|control| control.wait_for_pins(timeout))
    }

    fn supervisor_counts(&self) -> (usize, usize) {
        self.state.access(|state| {
            let routes = state
                .routes
                .values()
                .filter(|route| matches!(route, Route::Supervisor { .. }))
                .count()
                + state
                    .supervisor_roles
                    .values()
                    .filter(|role| {
                        matches!(state.routes.get(&role.root), Some(Route::Supervisor { .. }))
                    })
                    .count();
            (routes, state.controls.len())
        })
    }
}

impl LocalHandlePublication<'_> {
    /// Publish a reserved actor identity under this lease and return its
    /// direct token.
    pub(crate) fn register_actor(
        &self,
        actors: &crate::lifetime::live_actors::LiveActors,
        serial: u64,
        actor_id: u64,
        completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        if self.registered.replace(true) {
            return Err(LocalHandleError::PublicationAlreadyUsed);
        }
        Ok(actors.register(serial, actor_id, completion))
    }

    pub(crate) fn register_supervisor(
        &self,
        runtime_id: RuntimeId,
        supervisor: *mut crate::supervisor::HewSupervisor,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        if self.registered.replace(true) {
            return Err(LocalHandleError::PublicationAlreadyUsed);
        }
        self.handles
            .register_supervisor_reserved(runtime_id, supervisor)
    }
}

#[inline]
pub(crate) fn current_handles() -> Option<&'static LocalHandles> {
    crate::platform::executor::current_handles()
}

/// Runtime identity corresponding to the selected local-handle authority.
#[inline]
fn current_runtime_id() -> Option<RuntimeId> {
    crate::platform::executor::current_runtime_id()
}

/// Imported actor descriptor helpers on native runtimes.
#[cfg(not(target_arch = "wasm32"))]
mod imported_actors {
    use super::{allocate, current_handles, Arc, HewLocalPidId, LocalHandleError};

    /// Publish one admitted descriptor in the existing actor-handle authority.
    pub(crate) fn register_current_imported_actor(
        service: Arc<crate::hew_node::service_api::ImportedService>,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        let handles = current_handles().ok_or(LocalHandleError::ShuttingDown)?;
        let _publication = handles.begin_publication()?;
        let token = allocate().ok_or(LocalHandleError::Exhausted)?;
        handles.state.access(|state| {
            state.imports.insert(token, service);
            handles.import_count.fetch_add(1, super::Ordering::AcqRel);
        });
        Ok(token)
    }

    /// Borrow the descriptor without extending either peer's node session.
    pub(crate) fn current_imported_actor(
        token: HewLocalPidId,
    ) -> Option<Arc<crate::hew_node::service_api::ImportedService>> {
        let handles = current_handles()?;
        if handles.import_count.load(super::Ordering::Acquire) == 0 {
            return None;
        }
        handles
            .state
            .access(|state| state.imports.clone_service(token))
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) use imported_actors::{current_imported_actor, register_current_imported_actor};

/// Observe an actor's identity independently of descriptor allocation and grant liveness.
#[no_mangle]
pub extern "C" fn hew_actor_handle_identical(left: HewLocalPidId, right: HewLocalPidId) -> i32 {
    if left == right {
        return 1;
    }
    if let Some(equal) = crate::platform::host_io::imported_actor_handles_identical(left, right) {
        return i32::from(equal);
    }
    0
}

/// Copy an actor value, retaining its identity metadata or imported descriptor.
/// No actor value owns the target allocation or extends its lifecycle.
#[no_mangle]
pub extern "C" fn hew_actor_handle_retain(token: HewLocalPidId) -> HewLocalPidId {
    if token == HewLocalPidId::INVALID {
        return token;
    }
    if token.actor_serial().is_some() {
        if let Some(actors) = crate::platform::executor::current_live_actors_opt() {
            actors.retain_token(token);
        }
        return token;
    }
    #[cfg(not(target_arch = "wasm32"))]
    if let Some(handles) = current_handles() {
        if handles.import_count.load(Ordering::Acquire) != 0 {
            handles.state.access(|state| {
                state.imports.retain(token);
            });
        }
    }
    token
}

/// Release one actor value. The final value frees a retired identity's metadata
/// or an imported descriptor, independently of actor lifecycle and revocation.
#[no_mangle]
pub extern "C" fn hew_actor_handle_release(token: HewLocalPidId) {
    if token == HewLocalPidId::INVALID {
        return;
    }
    if token.actor_serial().is_some() {
        if let Some(actors) = crate::platform::executor::current_live_actors_opt() {
            actors.release_token(token);
        }
        return;
    }
    #[cfg(not(target_arch = "wasm32"))]
    if let Some(handles) = current_handles() {
        if handles.import_count.load(Ordering::Acquire) != 0 {
            let retired = handles.state.access(|state| {
                let dropped = state.imports.release(token);
                if dropped.is_some() {
                    handles.import_count.fetch_sub(1, Ordering::AcqRel);
                }
                dropped
            });
            drop(retired);
        }
    }
}

pub(crate) fn begin_supervisor_publication_in(
    handles: &LocalHandles,
) -> Result<LocalHandlePublication<'_>, LocalHandleError> {
    handles.begin_publication()
}

/// Whether the current runtime still admits spawn publication. Shutdown
/// closes it before waiting for in-flight spawns.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn current_publication_open_for_test() -> bool {
    current_handles().is_some_and(|handles| {
        handles
            .publication_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .accepting
    })
}

/// Close publication and wait for every in-flight spawn before bulk drain.
pub(crate) fn begin_current_shutdown() {
    if let Some(handles) = current_handles() {
        handles.begin_shutdown();
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn close_current_supervisors_for_cleanup(timeout: Duration) -> bool {
    current_handles().is_none_or(|handles| handles.close_supervisors_for_cleanup(timeout))
}

pub(crate) fn close_current_supervisor_teardown_admission() {
    if let Some(handles) = current_handles() {
        handles.close_supervisor_teardown_admission();
    }
}

pub(crate) fn wait_for_current_supervisor_teardowns(timeout: Duration) -> bool {
    current_handles().is_none_or(|handles| handles.wait_for_supervisor_teardowns(timeout))
}

pub(crate) fn assert_current_supervisors_empty() {
    let counts = current_handles().map_or((0, 0), LocalHandles::supervisor_counts);
    assert_eq!(
        counts,
        (0, 0),
        "local supervisor routes or controls survived runtime cleanup"
    );
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn current_supervisor_counts_for_test() -> (usize, usize) {
    current_handles().map_or((0, 0), LocalHandles::supervisor_counts)
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn current_supervisor_teardown_state_for_test() -> (bool, usize) {
    current_handles().map_or((false, 0), |handles| {
        let state = handles
            .supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        (state.accepting, state.in_flight)
    })
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn install_current_supervisor_teardown_drain_hook_for_test(
    entered: std::sync::Arc<std::sync::Barrier>,
    release: std::sync::Arc<std::sync::Barrier>,
) {
    current_handles()
        .expect("runtime authority for supervisor teardown drain hook")
        .install_supervisor_teardown_drain_hook(entered, release);
}

pub(crate) fn pin_current_supervisor(token: HewLocalPidId) -> Option<SupervisorPin> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.pin_supervisor(runtime_id, token)
}

pub(crate) fn current_supervisor_role_owner(
    owner: HewLocalPidId,
    slot: u32,
    kind: SupervisorRoleKind,
) -> HewLocalPidId {
    let Some(handles) = current_handles() else {
        return HewLocalPidId::INVALID;
    };
    let Some(runtime_id) = current_runtime_id() else {
        return HewLocalPidId::INVALID;
    };
    handles
        .supervisor_role_owner(runtime_id, owner, slot, kind)
        .unwrap_or(HewLocalPidId::INVALID)
}

pub(crate) fn current_actor_role_owner_slot(
    token: HewLocalPidId,
) -> Option<(HewLocalPidId, u32, SupervisorRoleKind)> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.actor_role_owner_slot(runtime_id, token)
}

/// Recover only an existing canonical actor-role token from carried metadata.
/// Parsing a token never allocates a handle or confers actor authority.
pub(crate) fn carried_role(raw: u64) -> Option<HewLocalPidId> {
    let token = HewLocalPidId(usize::try_from(raw).ok()?);
    let (_, _, kind) = current_actor_role_owner_slot(token)?;
    (kind == SupervisorRoleKind::Actor).then_some(token)
}

/// The original stable control owns a role path, including nested roles.
pub(crate) fn current_actor_role_root(token: HewLocalPidId) -> Option<HewLocalPidId> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.state.access(|state| {
        let role = state.supervisor_roles.get(&token)?;
        match state.routes.get(&role.root)? {
            Route::Supervisor {
                runtime_id: owner, ..
            }
            | Route::RetiredSupervisor { runtime_id: owner }
                if *owner == runtime_id && role.kind == SupervisorRoleKind::Actor =>
            {
                Some(role.root)
            }
            _ => None,
        }
    })
}

/// Pin exactly the worker selected once by a carried semantic target.
/// The returned pin seam never resolves a replacement after selection.
pub(crate) fn with_current_target_actor<R>(
    target: crate::node_identity::Target,
    local_route: u16,
    run: impl FnOnce(*mut crate::actor::HewActor) -> R,
) -> Option<R> {
    let (id, serial) = match target {
        crate::node_identity::Target::Direct(serial) => {
            let serial = serial.get();
            if !crate::pid::actor_slot_fits_internal_alias(serial) {
                return None;
            }
            (crate::pid::hew_pid_make(local_route, serial), serial)
        }
        crate::node_identity::Target::Role(token) => {
            crate::supervisor::current_actor_role_identity(carried_role(token.get())?)?
        }
    };
    crate::lifetime::live_actors::with_actor_send_by_identity(id, serial, |pin| run(pin.as_ptr()))
}

/// Observe the stable control even after close has retired the direct route.
pub(crate) fn current_supervisor_completion(
    token: HewLocalPidId,
) -> Option<Arc<crate::actor_native::NativeActorCompletion>> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.state.access(|state| {
        let control = state.controls.get(&token)?;
        (control.runtime_id() == runtime_id).then(|| Arc::clone(&control.completion))
    })
}

/// Resolve an exact child completion retained before its owner route closed.
pub(crate) fn current_supervisor_role_wait_target(
    owner: HewLocalPidId,
    slot: u32,
    supervisor: bool,
) -> Option<crate::actor_native::NativeWaitTarget> {
    let owner = current_supervisor_role_wait_owner(owner)?;
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    let control = handles.state.access(|state| {
        let control = state.controls.get(&owner)?;
        (control.runtime_id() == runtime_id).then(|| Arc::clone(control))
    })?;
    control.role_wait_target(slot, supervisor)
}

/// Follow a retained nested role path after its root's direct route closes.
/// Each hop is the exact supervisor incarnation captured at owner shutdown.
pub(crate) fn current_supervisor_role_wait_owner(owner: HewLocalPidId) -> Option<HewLocalPidId> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    let (root, path) = handles.state.access(|state| {
        let mut current = owner;
        let mut path = Vec::new();
        while let Some(role) = state.supervisor_roles.get(&current) {
            if role.kind != SupervisorRoleKind::Supervisor {
                return (HewLocalPidId::INVALID, Vec::new());
            }
            path.push(role.slot);
            current = role.owner;
        }
        (current, path)
    });
    let mut token = root;
    for slot in path.into_iter().rev() {
        let control = handles
            .state
            .access(|state| state.controls.get(&token).cloned())?;
        if control.runtime_id() != runtime_id {
            return None;
        }
        token = control
            .role_wait_target(slot, true)
            .and_then(|target| target.supervisor_token)
            .or_else(|| {
                let pin = pin_current_supervisor(token)?;
                crate::supervisor::nested_child_token(pin.supervisor(), slot)
            })?;
    }
    Some(token)
}

pub(crate) fn current_supervisor_control_for_raw(
    token: HewLocalPidId,
    supervisor: *mut crate::supervisor::HewSupervisor,
) -> Option<Arc<SupervisorControl>> {
    current_handles()?.supervisor_control_for_raw(token, supervisor)
}

pub(crate) fn begin_current_supervisor_teardown() -> Option<SupervisorTeardownLease> {
    current_handles()?.begin_supervisor_teardown()
}

pub(crate) fn close_current_supervisor(control: &SupervisorControl) -> bool {
    let Some(handles) = current_handles() else {
        return false;
    };
    if current_runtime_id() != Some(control.runtime_id()) {
        return false;
    }
    let won_close = control.begin_close();
    handles.retire_supervisor_route(control);
    won_close
}

/// Resolve a direct actor token to its live actor in the current runtime.
#[inline]
pub(crate) fn resolve_current_actor(token: HewLocalPidId) -> Option<u64> {
    crate::lifetime::live_actors::resolve_token(token)
}

/// Pin the actor selected by a direct handle or a stable supervised role.
/// Role resolution preserves the full incarnation serial across the pin seam.
pub(crate) fn with_current_actor<R>(
    token: HewLocalPidId,
    f: impl FnOnce(*mut crate::actor::HewActor) -> R,
) -> Option<R> {
    if let Some(id) = resolve_current_actor(token) {
        return crate::lifetime::live_actors::with_actor_send_by_id(id, f);
    }
    if let Some((id, serial)) = crate::supervisor::current_actor_role_identity(token) {
        return crate::lifetime::live_actors::with_actor_send_by_identity(id, serial, |pin| {
            f(pin.as_ptr())
        });
    }
    None
}

/// Resolve an observation target even after its allocation has been reclaimed.
pub(crate) fn resolve_current_observation_actor(token: HewLocalPidId) -> Option<u64> {
    crate::lifetime::live_actors::observe_token(token)
}

/// Resolve the actor incarnation selected now by a direct handle or actor
/// role. An empty role is still a valid observation target and retains its
/// stable role token for the immediate terminal notification.
pub(crate) fn resolve_current_observed_target(token: HewLocalPidId) -> Option<ObservedActorTarget> {
    if let Some(actor_id) = resolve_current_observation_actor(token) {
        return Some(ObservedActorTarget::Actor(actor_id));
    }
    let (_, _, kind) = current_actor_role_owner_slot(token)?;
    if kind != SupervisorRoleKind::Actor {
        return None;
    }
    let incarnation = crate::supervisor::current_actor_role_identity(token);
    // A role token never falls back to a previous occupant when its slot is
    // empty.
    Some(ObservedActorTarget::Role { token, incarnation })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lifetime::live_actors::LiveActors;

    #[test]
    fn local_pid_identity_is_exactly_one_target_word() {
        assert_eq!(
            std::mem::size_of::<HewLocalPidId>(),
            std::mem::size_of::<usize>()
        );
        assert_eq!(
            std::mem::align_of::<HewLocalPidId>(),
            std::mem::align_of::<usize>()
        );
    }

    #[test]
    fn vacant_role_notification_keeps_the_complete_local_token() {
        let token = HewLocalPidId(usize::try_from((1_u64 << 55) | 0x1234).unwrap_or(usize::MAX));
        let target = crate::monitor::HewNotificationTarget::role(token);

        assert_eq!(target.kind, crate::monitor::DOWN_TARGET_ROLE);
        assert_eq!(target.slot, u64::try_from(token.as_usize()).unwrap());
        assert_eq!(target.session_incarnation, 0);
        assert_eq!(target.node_hi, 0);
        assert_eq!(target.node_lo, 0);

        let down = crate::monitor::HewDownMessage::role_stopped(17, token);
        assert_eq!(down.monitor_id, 17);
        assert_eq!(down.target, target);
        assert_eq!(down.reason_kind, 0);
        assert_eq!(down.crash_kind, 0);
    }

    #[test]
    fn allocator_refuses_exhaustion_below_the_actor_token_space() {
        let next = AtomicUsize::new(HewLocalPidId::ACTOR_TAG - 1);
        let last = allocate_from(&next).expect("last checked identity");
        assert_eq!(last.as_usize(), HewLocalPidId::ACTOR_TAG - 1);
        assert_eq!(last.actor_serial(), None);
        assert_eq!(allocate_from(&next), None);
        assert_eq!(
            next.load(std::sync::atomic::Ordering::Relaxed),
            HewLocalPidId::ACTOR_TAG
        );
    }

    #[test]
    fn actor_tokens_carry_their_serial_disjoint_from_counted_identities() {
        let token = HewLocalPidId::for_actor_serial(0x1234);
        assert_eq!(token.actor_serial(), Some(0x1234));
        assert_ne!(token, HewLocalPidId::INVALID);
        let counted = allocate().expect("counted identity");
        assert_eq!(counted.actor_serial(), None);
        assert_eq!(HewLocalPidId::INVALID.actor_serial(), None);
    }

    fn reserve_and_publish(
        publication: &LocalHandlePublication<'_>,
        actors: &LiveActors,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        let serial = actors.reserve().expect("identity slot");
        publication.register_actor(actors, serial, crate::pid::hew_pid_make(0, serial), None)
    }

    #[test]
    fn sequential_wasm_style_sessions_reopen_without_reusing_identity() {
        let handles = LocalHandles::new();
        let actors = LiveActors::new();
        let first = reserve_and_publish(&handles.begin_publication().unwrap(), &actors)
            .expect("first session route");
        handles.begin_shutdown();
        assert!(matches!(
            handles.begin_publication(),
            Err(LocalHandleError::ShuttingDown)
        ));

        handles.reopen_after_shutdown();
        let second = reserve_and_publish(&handles.begin_publication().unwrap(), &actors)
            .expect("reopened session route");
        assert_ne!(second, first);
        assert!(actors.resolve_token(second).is_some());
    }

    #[test]
    fn publication_lease_reserves_at_most_one_actor_route() {
        let handles = LocalHandles::new();
        let actors = LiveActors::new();
        let publication = handles.begin_publication().expect("publication lease");
        reserve_and_publish(&publication, &actors).expect("first reservation");
        assert_eq!(
            reserve_and_publish(&publication, &actors),
            Err(LocalHandleError::PublicationAlreadyUsed)
        );
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn shutdown_rejects_publication_that_reaches_gate_after_close() {
        let handles = std::sync::Arc::new(LocalHandles::new());
        let entered = std::sync::Arc::new(std::sync::Barrier::new(2));
        let release = std::sync::Arc::new(std::sync::Barrier::new(2));
        handles.install_admission_hook(
            std::sync::Arc::clone(&entered),
            std::sync::Arc::clone(&release),
        );

        let publisher_handles = std::sync::Arc::clone(&handles);
        let publisher = std::thread::spawn(move || {
            matches!(
                publisher_handles.begin_publication(),
                Err(LocalHandleError::ShuttingDown)
            )
        });
        entered.wait();

        // The late publisher has not acquired the gate. Shutdown closes it and
        // observes no admitted publications in the same critical section.
        handles.begin_shutdown();
        release.wait();
        assert!(publisher.join().expect("late publisher"));
    }
}
