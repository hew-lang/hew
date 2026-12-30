//! Stable identities for process-local actor and supervisor handles.

use rustc_hash::{FxHashMap, FxHashSet};
use std::cell::Cell;
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex, PoisonError};

use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::PoisonSafe;
use crate::runtime_id::RuntimeId;
use crate::util::{CondvarExt, MutexExt};

/// One-word semantic identity carried by an in-language actor handle.
///
/// Zero is reserved as the invalid/`None` niche. A direct actor token is the
/// address of its incarnation's identity slot under [`Self::ACTOR_TAG`], which
/// no other incarnation takes while a handle value holds it (`live_actors`).
/// Supervisor, role and import identities come from one process-global counter
/// below the tag and are never reset or reused.
#[repr(transparent)]
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub struct HewLocalPidId(usize);

impl HewLocalPidId {
    /// Invalid handle value and the scalar niche used by an `Option`-wrapped actor handle.
    pub const INVALID: Self = Self(0);

    /// High bit marking a direct actor token.
    const ACTOR_TAG: usize = 1 << (usize::BITS - 1);

    /// The direct token of the actor incarnation at this identity address.
    pub(crate) fn for_actor_address(address: u64) -> Self {
        let address = usize::try_from(address).expect("identity addresses fit one token word");
        debug_assert_eq!(address & Self::ACTOR_TAG, 0);
        Self(Self::ACTOR_TAG | address)
    }

    /// The identity address a direct token carries.
    pub(crate) fn actor_address(self) -> Option<u64> {
        (self.0 & Self::ACTOR_TAG != 0).then_some((self.0 & !Self::ACTOR_TAG) as u64)
    }

    /// Return the target-word representation used by the runtime ABI.
    #[must_use]
    pub const fn as_usize(self) -> usize {
        self.0
    }

    /// Rebuild a token from the word [`Self::as_usize`] returned.
    pub(crate) const fn from_usize(word: usize) -> Self {
        Self(word)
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
    Actor(ActorIncarnation),
    Role {
        token: HewLocalPidId,
        incarnation: Option<ActorIncarnation>,
    },
}

/// Supervisor and role identities of one runtime.
///
/// A supervisor identity lives while its direct route is open. A role lives
/// while its root's route is open, so the role a remote export or a carried
/// target names stays canonical. Once the root retires, each identity lives
/// until the last reference to it is released: a handle value naming it, or a
/// role it owns. Every role holds one reference on its owner, so the chain
/// up to the root stays resolvable while any role in it does.
#[derive(Default)]
struct LocalHandleState {
    supervisors: FxHashMap<HewLocalPidId, SupervisorIdentity>,
    controls: FxHashMap<HewLocalPidId, Arc<SupervisorControl>>,
    supervisor_tokens: FxHashMap<usize, HewLocalPidId>,
    supervisor_roles: FxHashMap<HewLocalPidId, SupervisorRole>,
    supervisor_role_tokens: FxHashMap<(HewLocalPidId, u32, SupervisorRoleKind), HewLocalPidId>,
    imports: crate::platform::host_io::ImportedActorRegistry,
    #[cfg(not(target_arch = "wasm32"))]
    lookups: FxHashMap<HewLocalPidId, lookup::Lookup>,
}

/// One supervisor incarnation's identity.
struct SupervisorIdentity {
    runtime_id: RuntimeId,
    /// The direct route has closed: the identity admits no new access.
    retired: bool,
    /// The incarnation's role book, kept while a reference names it so a role
    /// path still reaches it once the allocation is reclaimed.
    book: Arc<crate::supervisor::RoleBook>,
    /// Handle values naming this supervisor, plus the roles it owns.
    refs: usize,
    /// Roles rooted here, minted while the route was open. Retirement
    /// reclaims those no reference names.
    roles: FxHashSet<HewLocalPidId>,
    /// The incarnation's completion, kept with the identity so `stopped`
    /// still reads how the tree ended once its control is reclaimed.
    completion: Arc<crate::actor_native::NativeActorCompletion>,
}

/// The disjoint declared child rosters share one canonical role-token table.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum SupervisorRoleKind {
    Actor,
    Supervisor,
}

/// A stable declared role, independent of its current occupant.
struct SupervisorRole {
    kind: SupervisorRoleKind,
    root: HewLocalPidId,
    owner: HewLocalPidId,
    slot: u32,
    /// A held member whose slot has been recycled is no longer canonical.
    /// Its token names this terminal observation until the last release.
    ended: Option<crate::monitor::TerminalMonitorReason>,
    /// Handle values naming this role, plus the nested roles it owns.
    refs: usize,
}

impl LocalHandleState {
    /// The identity behind `root`, if it belongs to `runtime_id`.
    fn supervisor_in(
        &self,
        runtime_id: RuntimeId,
        root: HewLocalPidId,
    ) -> Option<&SupervisorIdentity> {
        self.supervisors
            .get(&root)
            .filter(|identity| identity.runtime_id == runtime_id)
    }

    /// The control of the supervisor `token` names while its direct route is
    /// open.
    fn open_control(
        &self,
        runtime_id: RuntimeId,
        token: HewLocalPidId,
    ) -> Option<Arc<SupervisorControl>> {
        self.supervisor_in(runtime_id, token)
            .filter(|identity| !identity.retired)?;
        self.controls.get(&token).cloned()
    }

    /// The canonical role `(owner, slot, kind)` names, with one reference
    /// added for the caller, or `None` when `owner` is no identity here.
    fn mint_role(
        &mut self,
        runtime_id: RuntimeId,
        owner: HewLocalPidId,
        slot: u32,
        kind: SupervisorRoleKind,
    ) -> Option<HewLocalPidId> {
        let root = self
            .supervisor_roles
            .get(&owner)
            .map_or(owner, |role| role.root);
        let retired = self.supervisor_in(runtime_id, root)?.retired;
        if let Some(&token) = self.supervisor_role_tokens.get(&(owner, slot, kind)) {
            self.retain(token);
            return Some(token);
        }
        let token = allocate()?;
        self.supervisor_roles.insert(
            token,
            SupervisorRole {
                kind,
                root,
                owner,
                slot,
                ended: None,
                refs: 1,
            },
        );
        self.supervisor_role_tokens
            .insert((owner, slot, kind), token);
        // The role keeps its owner resolvable.
        self.retain(owner);
        if !retired {
            if let Some(identity) = self.supervisors.get_mut(&root) {
                identity.roles.insert(token);
            }
        }
        Some(token)
    }

    /// Add one reference to a supervisor or role identity. Returns whether
    /// `token` names one.
    fn retain(&mut self, token: HewLocalPidId) -> bool {
        if let Some(role) = self.supervisor_roles.get_mut(&token) {
            role.refs += 1;
            true
        } else if let Some(identity) = self.supervisors.get_mut(&token) {
            identity.refs += 1;
            true
        } else {
            false
        }
    }

    /// Release one reference to a supervisor or role identity, reclaiming
    /// each identity in the owner chain whose last reference this was and
    /// whose root or member has retired. Returns whether `token` named one.
    fn release(&mut self, token: HewLocalPidId) -> bool {
        let known =
            self.supervisor_roles.contains_key(&token) || self.supervisors.contains_key(&token);
        let mut next = Some(token);
        while let Some(token) = next.take() {
            if let Some(role) = self.supervisor_roles.get_mut(&token) {
                role.refs = role
                    .refs
                    .checked_sub(1)
                    .expect("unowned supervisor role release");
                let (refs, root) = (role.refs, role.root);
                if refs == 0 && (role.ended.is_some() || self.supervisors[&root].retired) {
                    next = self.reclaim_role(token);
                }
            } else if let Some(identity) = self.supervisors.get_mut(&token) {
                identity.refs = identity
                    .refs
                    .checked_sub(1)
                    .expect("unowned supervisor identity release");
                if identity.refs == 0 && identity.retired {
                    self.supervisors.remove(&token);
                }
            }
        }
        known
    }

    /// Remove an unreferenced role and return the owner whose reference it held.
    fn reclaim_role(&mut self, token: HewLocalPidId) -> Option<HewLocalPidId> {
        let role = self.supervisor_roles.remove(&token)?;
        if role.ended.is_none() {
            self.supervisor_role_tokens
                .remove(&(role.owner, role.slot, role.kind));
        }
        Some(role.owner)
    }

    /// The old token must stop being canonical before the slot gets its
    /// next generation. Keep a tombstone only while a handle names it.
    fn retire_member_role(
        &mut self,
        token: HewLocalPidId,
        ended: crate::monitor::TerminalMonitorReason,
    ) {
        let Some(role) = self.supervisor_roles.get_mut(&token) else {
            return;
        };
        role.ended = Some(ended);
        self.supervisor_role_tokens
            .remove(&(role.owner, role.slot, role.kind));
        if let Some(root) = self.supervisors.get_mut(&role.root) {
            root.roles.remove(&token);
        }
        if role.refs == 0 {
            if let Some(owner) = self.reclaim_role(token) {
                self.release(owner);
            }
        }
    }

    /// Close a supervisor's direct route and reclaim what no reference names.
    fn retire_supervisor(&mut self, token: HewLocalPidId, runtime_id: RuntimeId) {
        let Some(identity) = self
            .supervisors
            .get_mut(&token)
            .filter(|identity| identity.runtime_id == runtime_id && !identity.retired)
        else {
            return;
        };
        identity.retired = true;
        for role in std::mem::take(&mut identity.roles) {
            if self
                .supervisor_roles
                .get(&role)
                .is_some_and(|role| role.refs == 0)
            {
                if let Some(owner) = self.reclaim_role(role) {
                    self.release(owner);
                }
            }
        }
        if self
            .supervisors
            .get(&token)
            .is_some_and(|identity| identity.refs == 0)
        {
            self.supervisors.remove(&token);
        }
    }
}

use super::pin_state::PinState;

/// One supervisor incarnation on a role path: its direct token and its role
/// book, which outlives its allocation.
#[derive(Clone)]
pub(crate) struct RoleOwner {
    pub(crate) token: HewLocalPidId,
    pub(crate) book: Arc<crate::supervisor::RoleBook>,
}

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
    /// The incarnation's role book, which a role path still reaches once the
    /// direct route has closed.
    book: Arc<crate::supervisor::RoleBook>,
    direct_id: HewLocalPidId,
    runtime_id: RuntimeId,
    pins: PinState,
    /// Pins held past the runtime call that took them: see [`HeldSupervisorPin`].
    held_pins: AtomicUsize,
    /// The claimed teardown owner gave the live allocation back to canonical
    /// cleanup as a root and kept its claim. A losing stop reads this through
    /// its control reference, never through the allocation.
    handed_back: AtomicBool,
    /// Forceful request remains reachable after the direct route closes so a
    /// terminate can escalate an in-progress graceful supervisor stop.
    terminate_requested: AtomicBool,
    stop_constraint: Mutex<Option<SupervisorStopConstraint>>,
    /// The parent's group restart this supervisor's stop belongs to.
    group_stop: std::sync::OnceLock<Arc<crate::supervisor::GroupStop>>,
    completion: Arc<crate::actor_native::NativeActorCompletion>,
    /// Cancellation of the declared-child invocation the supervisor is
    /// running, which teardown requests without touching the suspended frame.
    construction: Mutex<Option<crate::coro_state::RetainedCancellation>>,
    /// Cancellations of the set-member starts whose `init` is running beside
    /// the serialized invocation, by start number.
    member_starts: Mutex<Vec<(u64, crate::coro_state::RetainedCancellation)>>,
    next_member_start: std::sync::atomic::AtomicU64,
    /// A crash restart's construction is under way: a shutdown request or a
    /// signal cancels its invocation (spec 5.3).
    rebuilding: AtomicBool,
    parent_stop_notification: Mutex<Option<(HewLocalPidId, u32)>>,
    drain_mutex: Mutex<()>,
    drained: Condvar,
}

impl std::fmt::Debug for SupervisorControl {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SupervisorControl")
            .field("direct_id", &self.direct_id)
            .finish_non_exhaustive()
    }
}

impl SupervisorControl {
    fn new(
        supervisor: *mut crate::supervisor::HewSupervisor,
        direct_id: HewLocalPidId,
        runtime_id: RuntimeId,
        book: Arc<crate::supervisor::RoleBook>,
    ) -> Self {
        Self {
            supervisor_addr: supervisor as usize,
            book,
            direct_id,
            runtime_id,
            pins: PinState::new(),
            held_pins: AtomicUsize::new(0),
            handed_back: AtomicBool::new(false),
            terminate_requested: AtomicBool::new(false),
            stop_constraint: Mutex::new(None),
            group_stop: std::sync::OnceLock::new(),
            completion: Arc::default(),
            construction: Mutex::new(None),
            member_starts: Mutex::new(Vec::new()),
            next_member_start: std::sync::atomic::AtomicU64::new(0),
            rebuilding: AtomicBool::new(false),
            parent_stop_notification: Mutex::new(None),
            drain_mutex: Mutex::new(()),
            drained: Condvar::new(),
        }
    }

    pub(crate) fn request_terminate(&self) {
        self.terminate_requested.store(true, Ordering::Release);
        crate::program_end::idle_edge();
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

    /// Record that the parent's group restart stops this supervisor.
    pub(crate) fn record_group_stop(&self, group: Arc<crate::supervisor::GroupStop>) {
        let _ = self.group_stop.set(group);
    }

    /// Add the group restarts this supervisor's stop belongs to: its own, and
    /// those of the stop it inherits.
    pub(crate) fn group_stops(&self, groups: &mut Vec<Arc<crate::supervisor::GroupStop>>) {
        groups.extend(self.group_stop.get().cloned());
        let parent = self
            .stop_constraint
            .lock_or_recover()
            .as_ref()
            .map(|constraint| Arc::clone(&constraint.parent));
        if let Some(parent) = parent {
            parent.group_stops(groups);
        }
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
        if let Some(hooks) = crate::node_hooks::get() {
            (hooks.retire_role)(self.direct_id);
        }
        let parent = self
            .parent_stop_notification
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some((parent, slot)) = parent {
            crate::supervisor::notify_child_supervisor_stopped(parent, slot, self.direct_id);
        }
        stall_note!("supervisor {:?} finishes", self.direct_id);
        self.completion.finish(0);
        // No crash below can ask for a ruling its subtree was handed now.
        crate::exit_status::forget_answered_subtrees();
    }

    /// A stall left the tree behind: release every waiter for its end. The
    /// tree goes back to runtime cleanup, which may still reclaim it.
    pub(crate) fn leave_terminal(&self) {
        self.completion.leave();
        crate::exit_status::forget_answered_subtrees();
    }

    /// The running child invocation's cancellation registration.
    pub(crate) fn construction(
        &self,
    ) -> std::sync::MutexGuard<'_, Option<crate::coro_state::RetainedCancellation>> {
        self.construction.lock_or_recover()
    }

    /// Mark a crash restart's construction as under way, or as over.
    pub(crate) fn set_rebuilding(&self, rebuilding: bool) {
        self.rebuilding.store(rebuilding, Ordering::SeqCst);
    }

    /// Cancel the invocation of a crash restart's construction, if one is
    /// under way: a shutdown request or a signal arrived (spec 5.3).
    pub(crate) fn cancel_reconstruction(&self) {
        if self.rebuilding.load(Ordering::SeqCst) {
            self.cancel_serialized(crate::fault::HEW_FAULT_CANCELLED);
        }
    }

    /// Cancel the serialized invocation: initial construction's or a
    /// restart's.
    pub(crate) fn cancel_serialized(&self, reason: i32) {
        if let Some(construction) = self.construction().as_ref() {
            construction.cancel(reason);
        }
    }

    /// Cancel every invocation the supervisor runs: the serialized one and
    /// each member start's.
    pub(crate) fn cancel_construction(&self, reason: i32) {
        self.cancel_serialized(reason);
        for (_, start) in self.member_starts.lock_or_recover().iter() {
            start.cancel(reason);
        }
    }

    /// How many member starts still have their `init` under way.
    #[cfg(test)]
    pub(crate) fn member_starts_len(&self) -> usize {
        self.member_starts.lock_or_recover().len()
    }

    /// Register a member start's cancellation and return its number.
    pub(crate) fn register_member_start(
        &self,
        cancellation: crate::coro_state::RetainedCancellation,
    ) -> u64 {
        let id = self.next_member_start.fetch_add(1, Ordering::Relaxed);
        self.member_starts
            .lock_or_recover()
            .push((id, cancellation));
        id
    }

    /// Cancel one member start, if its `init` is still running.
    pub(crate) fn cancel_member_start(&self, id: u64, reason: i32) {
        if let Some((_, start)) = self
            .member_starts
            .lock_or_recover()
            .iter()
            .find(|(start, _)| *start == id)
        {
            start.cancel(reason);
        }
    }

    /// A member start's `init` has returned.
    pub(crate) fn finish_member_start(&self, id: u64) {
        self.member_starts
            .lock_or_recover()
            .retain(|(start, _)| *start != id);
    }

    pub(crate) fn notify_parent_on_stop(&self, parent: HewLocalPidId, slot: u32) {
        *self
            .parent_stop_notification
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some((parent, slot));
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

    #[cfg(test)]
    pub(crate) fn teardown_is_claimed(&self) -> bool {
        self.pins.teardown_is_claimed()
    }

    /// Whether a teardown has closed stable access to the supervisor.
    #[cfg(test)]
    pub(crate) fn is_closing(&self) -> bool {
        !self.pins.accepts_pins()
    }

    /// Whether stable access is closed and every admitted operation drained.
    pub(crate) fn is_closed_and_drained(&self) -> bool {
        self.pins.is_closed_and_drained()
    }

    /// Close new admission. Returns true only to the linearization winner.
    pub(crate) fn begin_close(&self) -> bool {
        self.pins.begin_close()
    }

    /// Whether an admitted operation still holds a pin.
    pub(crate) fn has_pins(&self) -> bool {
        self.pins.has_pins()
    }

    /// Whether a teardown parked on this closed supervisor's pins moves
    /// again without anything else moving: a pin is held that its runtime
    /// call releases, or the pins have drained and the last release's edge
    /// is in flight. The holder may be a thread no turn counts, such as the
    /// process thread reading an armed restart's supervisors for a stall.
    ///
    /// A drained count cannot stay true for a parked teardown: once the
    /// supervisor closes, its count reaches zero only through a release that
    /// then raises an edge, which takes every parked teardown off the parked
    /// list, and a teardown that parks after the drain sampled its edges
    /// before it looked, so it runs again at once.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn pins_end_by_themselves(&self) -> bool {
        let pins = self.pins.pin_count();
        pins == 0 || pins > self.held_pins.load(Ordering::SeqCst)
    }

    /// Wait until every pin is released. The last release raises an edge.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn wait_for_pins(&self) {
        let mut guard = self
            .drain_mutex
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        while self.pins.has_pins() {
            if crate::driver::active() {
                drop(guard);
                crate::driver::step();
                guard = self
                    .drain_mutex
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner);
                continue;
            }
            guard = self
                .drained
                .wait(guard)
                .unwrap_or_else(PoisonError::into_inner);
        }
    }
}

/// Stable access to a live supervisor, for the runtime call that took it. A
/// pin kept past that call is a [`HeldSupervisorPin`].
pub(crate) struct SupervisorPin(Arc<SupervisorControl>);

impl SupervisorPin {
    /// Keep the pin past the runtime call that took it: a set member's start
    /// keeps its reservation while `init` runs. What releases it is program
    /// work, so a teardown waiting on it waits like on any other.
    pub(crate) fn hold(self) -> HeldSupervisorPin {
        self.0.held_pins.fetch_add(1, Ordering::SeqCst);
        HeldSupervisorPin(self)
    }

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
            #[cfg(test)]
            crate::supervisor::order_hooks::hit(
                crate::supervisor::order_hooks::Point::PinsDrained,
                self.0.supervisor() as usize,
            );
            let _guard = self
                .0
                .drain_mutex
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            self.0.drained.notify_all();
            crate::program_end::idle_edge();
        }
    }
}

/// A pin kept past the runtime call that took it.
pub(crate) struct HeldSupervisorPin(SupervisorPin);

impl HeldSupervisorPin {
    pub(crate) fn supervisor(&self) -> *mut crate::supervisor::HewSupervisor {
        self.0.supervisor()
    }
}

impl Drop for HeldSupervisorPin {
    fn drop(&mut self) {
        // Counted out first: while the pin itself remains, it reads as one
        // its call releases, and its release raises the edge.
        self.0 .0.held_pins.fetch_sub(1, Ordering::SeqCst);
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
    /// Publications bound by `Node.publish`.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) names: crate::hew_node::names::LocalNames,
    publication_gate: PublicationGate,
    supervisor_teardown_gate: SupervisorTeardownGate,
    #[cfg(test)]
    admission_hook: Mutex<AdmissionHook>,
    #[cfg(all(test, not(target_arch = "wasm32")))]
    supervisor_teardown_drain_hook: Mutex<AdmissionHook>,
}

/// Admits publications until shutdown closes it. Every spawn passes through,
/// so admission is one atomic and only a closing drain takes the lock.
struct PublicationGate {
    admitted: PinState,
    drain: Mutex<()>,
    idle: Condvar,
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
            drop(state);
            // The program's stop waits for the stops already under way.
            crate::program_end::idle_edge();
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
        let gate = &self.handles.publication_gate;
        if gate.admitted.release_pin() {
            let _drain = gate.drain.lock_or_recover();
            gate.idle.notify_all();
        }
    }
}

impl LocalHandles {
    pub(crate) fn new() -> Self {
        Self {
            state: PoisonSafe::new(LocalHandleState::default()),
            #[cfg(not(target_arch = "wasm32"))]
            import_count: AtomicUsize::new(0),
            #[cfg(not(target_arch = "wasm32"))]
            names: crate::hew_node::names::LocalNames::default(),
            publication_gate: PublicationGate {
                admitted: PinState::new(),
                drain: Mutex::new(()),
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
        if !self.publication_gate.admitted.try_pin() {
            return Err(LocalHandleError::ShuttingDown);
        }
        Ok(LocalHandlePublication {
            handles: self,
            registered: Cell::new(false),
        })
    }

    pub(crate) fn begin_shutdown(&self) {
        let gate = &self.publication_gate;
        gate.admitted.begin_close();
        let mut drain = gate.drain.lock_or_recover();
        while gate.admitted.has_pins() {
            drain = gate.idle.wait_or_recover(drain);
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

    /// How many supervisor teardown leases are held: teardowns under way,
    /// and roots taken for a stop.
    fn supervisor_teardowns_in_flight(&self) -> usize {
        self.supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .in_flight
    }

    pub(crate) fn close_supervisor_teardown_admission(&self) {
        self.supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .accepting = false;
    }

    #[cfg(test)]
    fn reopen_after_shutdown(&self) {
        self.publication_gate.admitted.reopen();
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
        book: Arc<crate::supervisor::RoleBook>,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        let supervisor_addr = supervisor as usize;
        self.state.access(|state| {
            if state.supervisor_tokens.contains_key(&supervisor_addr) {
                return Err(LocalHandleError::SupervisorAlreadyRegistered);
            }
            let token = allocate().ok_or(LocalHandleError::Exhausted)?;
            let control = Arc::new(SupervisorControl::new(
                supervisor,
                token,
                runtime_id,
                Arc::clone(&book),
            ));
            match state.supervisors.entry(token) {
                std::collections::hash_map::Entry::Vacant(entry) => {
                    entry.insert(SupervisorIdentity {
                        runtime_id,
                        retired: false,
                        book,
                        refs: 0,
                        roles: FxHashSet::default(),
                        completion: Arc::clone(&control.completion),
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
        // One critical section resolves the owner path and its root's control:
        // every role lookup in the runtime takes this lock.
        let (control, path) = self.state.access(|state| {
            let mut current = token;
            let mut path = Vec::new();
            while let Some(role) = state.supervisor_roles.get(&current) {
                if role.kind != SupervisorRoleKind::Supervisor {
                    return None;
                }
                path.push(role.slot);
                current = role.owner;
            }
            Some((state.open_control(runtime_id, current)?, path))
        })?;
        let mut pin = control.try_pin()?;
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
        let control = self
            .state
            .access(|state| state.open_control(runtime_id, token))?;
        control.try_pin()
    }

    /// Mint the canonical role from an owned `owner` reference, which this
    /// consumes, and return an owned reference to the role.
    fn supervisor_role_owner(
        &self,
        runtime_id: RuntimeId,
        owner: HewLocalPidId,
        slot: u32,
        kind: SupervisorRoleKind,
    ) -> Option<HewLocalPidId> {
        self.state.access(|state| {
            let role = state.mint_role(runtime_id, owner, slot, kind);
            state.release(owner);
            role
        })
    }

    fn actor_role_owner_slot(
        &self,
        runtime_id: RuntimeId,
        token: HewLocalPidId,
    ) -> Option<(HewLocalPidId, crate::supervisor::Slot)> {
        self.state.access(|state| {
            let role = state.supervisor_roles.get(&token)?;
            state.supervisor_in(runtime_id, role.root)?;
            let slot = crate::supervisor::Slot::new(
                role.slot,
                role.kind == SupervisorRoleKind::Supervisor,
            );
            Some((role.owner, slot.through(token)))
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
            state.retire_supervisor(control.direct_id(), control.runtime_id());
            if state.supervisor_tokens.get(&control.supervisor_addr) == Some(&control.direct_id()) {
                state.supervisor_tokens.remove(&control.supervisor_addr);
            }
        });
    }

    /// The root incarnation of the role path `owner` names, and the nested
    /// slots from it down to `owner`.
    fn role_path(
        &self,
        runtime_id: RuntimeId,
        owner: HewLocalPidId,
    ) -> Option<(RoleOwner, Vec<u32>)> {
        self.state.access(|state| {
            let mut current = owner;
            let mut path = Vec::new();
            while let Some(role) = state.supervisor_roles.get(&current) {
                if role.kind != SupervisorRoleKind::Supervisor {
                    return None;
                }
                path.push(role.slot);
                current = role.owner;
            }
            path.reverse();
            let book = state
                .supervisor_in(runtime_id, current)
                .map(|root| Arc::clone(&root.book))
                .or_else(|| {
                    let control = state.controls.get(&current)?;
                    (control.runtime_id() == runtime_id).then(|| Arc::clone(&control.book))
                })?;
            Some((
                RoleOwner {
                    token: current,
                    book,
                },
                path,
            ))
        })
    }

    pub(crate) fn remove_supervisor_control(&self, control: &SupervisorControl) {
        self.state.access(|state| {
            let matches = state
                .controls
                .get(&control.direct_id())
                .is_some_and(|stored| ptr::eq(stored.as_ref(), control));
            if matches {
                state.controls.remove(&control.direct_id());
            }
        });
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn close_supervisors_for_cleanup(&self) {
        let controls = self
            .state
            .access(|state| state.controls.values().cloned().collect::<Vec<_>>());
        for control in &controls {
            control.begin_close();
            self.retire_supervisor_route(control);
        }
        for control in &controls {
            control.wait_for_pins();
        }
    }

    /// `(open supervisor routes and roles rooted under them, controls)`.
    fn supervisor_counts(&self) -> (usize, usize) {
        self.state.access(|state| {
            let open = |root: &HewLocalPidId| {
                state
                    .supervisors
                    .get(root)
                    .is_some_and(|identity| !identity.retired)
            };
            let routes = state.supervisors.keys().filter(|token| open(token)).count()
                + state
                    .supervisor_roles
                    .values()
                    .filter(|role| open(&role.root))
                    .count();
            (routes, state.controls.len())
        })
    }

    /// `(supervisor identities, role identities)` this runtime still holds.
    #[cfg(test)]
    fn identity_counts(&self) -> (usize, usize) {
        self.state
            .access(|state| (state.supervisors.len(), state.supervisor_roles.len()))
    }
}

impl LocalHandlePublication<'_> {
    /// Publish a reserved actor identity under this lease and return its
    /// direct token.
    pub(crate) fn register_actor(
        &self,
        actors: &crate::lifetime::live_actors::LiveActors,
        reservation: crate::lifetime::live_actors::Reservation,
        actor_id: u64,
        completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        if self.registered.replace(true) {
            return Err(LocalHandleError::PublicationAlreadyUsed);
        }
        Ok(actors.register(reservation, actor_id, completion))
    }

    /// Register `supervisor` with the ends its roles will record, which its
    /// identity keeps while a reference names it.
    pub(crate) fn register_supervisor(
        &self,
        runtime_id: RuntimeId,
        supervisor: *mut crate::supervisor::HewSupervisor,
        book: Arc<crate::supervisor::RoleBook>,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        if self.registered.replace(true) {
            return Err(LocalHandleError::PublicationAlreadyUsed);
        }
        self.handles
            .register_supervisor_reserved(runtime_id, supervisor, book)
    }
}

#[inline]
pub(crate) fn current_handles() -> Option<crate::platform::executor::RuntimeSubRef<LocalHandles>> {
    crate::platform::executor::current_handles()
}

/// Runtime identity corresponding to the selected local-handle authority.
#[inline]
fn current_runtime_id() -> Option<RuntimeId> {
    crate::platform::executor::current_runtime_id()
}

#[cfg(not(target_arch = "wasm32"))]
mod lookup;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use lookup::{lookup_authority, mint_lookup, PublicationAuthority};

/// A borrowed handle's underlying target, provided the grant remains valid.
#[inline]
pub(crate) fn admitted_actor(token: HewLocalPidId) -> Option<HewLocalPidId> {
    #[cfg(not(target_arch = "wasm32"))]
    {
        lookup::admitted(token)
    }
    #[cfg(target_arch = "wasm32")]
    {
        Some(token)
    }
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
    #[cfg(not(target_arch = "wasm32"))]
    let (left, right) = (lookup::identity(left), lookup::identity(right));
    if left == right {
        return 1;
    }
    if let Some(equal) = crate::platform::host_io::imported_actor_handles_identical(left, right) {
        return i32::from(equal);
    }
    0
}

/// Copy an actor, supervisor or role value, retaining its identity or imported
/// descriptor. No handle value owns the target allocation or extends its
/// lifecycle.
#[no_mangle]
pub extern "C" fn hew_actor_handle_retain(token: HewLocalPidId) -> HewLocalPidId {
    if token == HewLocalPidId::INVALID {
        return token;
    }
    if token.actor_address().is_some() {
        if let Some(actors) = crate::platform::executor::current_live_actors_opt() {
            actors.retain_token(token);
        }
        return token;
    }
    if let Some(handles) = current_handles() {
        handles.state.access(|state| {
            #[cfg(not(target_arch = "wasm32"))]
            if let Some(lookup) = state.lookups.get_mut(&token) {
                lookup.refs += 1;
                return;
            }
            if !state.retain(token) {
                state.imports.retain(token);
            }
        });
    }
    token
}

/// Release one actor, supervisor or role value. The final value frees a
/// retired identity or an imported descriptor, independently of actor
/// lifecycle and revocation.
#[no_mangle]
pub extern "C" fn hew_actor_handle_release(token: HewLocalPidId) {
    if token == HewLocalPidId::INVALID {
        return;
    }
    if token.actor_address().is_some() {
        if let Some(actors) = crate::platform::executor::current_live_actors_opt() {
            actors.release_token(token);
        }
        return;
    }
    if let Some(handles) = current_handles() {
        #[cfg(not(target_arch = "wasm32"))]
        let mut released_lookup = None;
        let dropped = handles.state.access(|state| {
            #[cfg(not(target_arch = "wasm32"))]
            if let Some(lookup) = state.lookups.get_mut(&token) {
                lookup.refs -= 1;
                if lookup.refs == 0 {
                    released_lookup = state.lookups.remove(&token);
                }
                return None;
            }
            if state.release(token) {
                return None;
            }
            let dropped = state.imports.release(token);
            #[cfg(not(target_arch = "wasm32"))]
            if dropped.is_some() {
                handles.import_count.fetch_sub(1, Ordering::AcqRel);
            }
            Some(dropped)
        });
        // Dropping a descriptor can re-enter this table to release a role.
        #[cfg(not(target_arch = "wasm32"))]
        drop(released_lookup);
        drop(dropped);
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
    current_handles().is_some_and(|handles| handles.publication_gate.admitted.accepts_pins())
}

/// Close publication and wait for every in-flight spawn before bulk drain.
pub(crate) fn begin_current_shutdown() {
    if let Some(handles) = current_handles() {
        handles.begin_shutdown();
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn close_current_supervisors_for_cleanup() {
    if let Some(handles) = current_handles() {
        handles.close_supervisors_for_cleanup();
    }
}

pub(crate) fn close_current_supervisor_teardown_admission() {
    if let Some(handles) = current_handles() {
        handles.close_supervisor_teardown_admission();
    }
}

/// Whether a supervisor's teardown is under way on the current runtime.
pub(crate) fn current_supervisor_teardowns_in_flight() -> bool {
    current_supervisor_teardown_leases() != 0
}

/// How many supervisor teardown leases the current runtime holds: teardowns
/// under way, and roots taken for a stop.
pub(crate) fn current_supervisor_teardown_leases() -> usize {
    current_handles().map_or(0, |h| h.supervisor_teardowns_in_flight())
}

/// Wait until every supervisor teardown under way has finished. Each one
/// releases its lease when it finishes, which is the edge this waits on.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn wait_for_current_supervisor_teardowns() {
    let Some(handles) = current_handles() else {
        return;
    };
    let mut state = handles
        .supervisor_teardown_gate
        .state
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    #[cfg(all(test, not(target_arch = "wasm32")))]
    if state.in_flight != 0 {
        drop(state);
        handles.run_supervisor_teardown_drain_hook();
        state = handles
            .supervisor_teardown_gate
            .state
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
    }
    while state.in_flight != 0 {
        if crate::driver::active() {
            drop(state);
            crate::driver::step();
            state = handles
                .supervisor_teardown_gate
                .state
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            continue;
        }
        state = handles
            .supervisor_teardown_gate
            .idle
            .wait(state)
            .unwrap_or_else(PoisonError::into_inner);
    }
}

pub(crate) fn assert_current_supervisors_empty() {
    let counts = current_handles().map_or((0, 0), |h| h.supervisor_counts());
    assert_eq!(
        counts,
        (0, 0),
        "local supervisor routes or controls survived runtime cleanup"
    );
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn current_supervisor_counts_for_test() -> (usize, usize) {
    current_handles().map_or((0, 0), |h| h.supervisor_counts())
}

/// `(supervisor identities, role identities)` the current runtime holds.
#[cfg(test)]
pub(crate) fn current_supervisor_identity_counts_for_test() -> (usize, usize) {
    current_handles().map_or((0, 0), |h| h.identity_counts())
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

/// Every supervisor incarnation whose route is still open on the current
/// runtime.
pub(crate) fn current_supervisor_tokens() -> Vec<HewLocalPidId> {
    current_handles().map_or_else(Vec::new, |handles| {
        handles.state.access(|state| {
            state
                .supervisors
                .iter()
                .filter(|(_, identity)| !identity.retired)
                .map(|(token, _)| *token)
                .collect()
        })
    })
}

pub(crate) fn pin_current_supervisor(token: HewLocalPidId) -> Option<SupervisorPin> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.pin_supervisor(runtime_id, token)
}

/// Mint a canonical role from an owned `owner` value, which this consumes,
/// and return an owned role value.
pub(crate) fn current_supervisor_role_owner(
    owner: HewLocalPidId,
    slot: u32,
    kind: SupervisorRoleKind,
) -> HewLocalPidId {
    let Some(handles) = current_handles() else {
        return HewLocalPidId::INVALID;
    };
    let Some(runtime_id) = current_runtime_id() else {
        hew_actor_handle_release(owner);
        return HewLocalPidId::INVALID;
    };
    handles
        .supervisor_role_owner(runtime_id, owner, slot, kind)
        .unwrap_or(HewLocalPidId::INVALID)
}

pub(crate) fn retire_current_member_role(
    token: HewLocalPidId,
    ended: crate::monitor::TerminalMonitorReason,
) {
    if let Some(handles) = current_handles() {
        handles
            .state
            .access(|state| state.retire_member_role(token, ended));
    }
}

pub(crate) fn retired_member_end(
    token: HewLocalPidId,
) -> Option<crate::monitor::TerminalMonitorReason> {
    current_handles()?
        .state
        .access(|state| state.supervisor_roles.get(&token)?.ended)
}

pub(crate) fn current_actor_role_owner_slot(
    token: HewLocalPidId,
) -> Option<(HewLocalPidId, crate::supervisor::Slot)> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.actor_role_owner_slot(runtime_id, token)
}

/// Recover only an existing canonical actor-role token from carried metadata.
/// Parsing a token never allocates a handle or confers actor authority.
pub(crate) fn carried_role(raw: u64) -> Option<HewLocalPidId> {
    let token = HewLocalPidId(usize::try_from(raw).ok()?);
    let (_, slot) = current_actor_role_owner_slot(token)?;
    (!slot.nested).then_some(token)
}

/// The original stable control owns a role path, including nested roles.
pub(crate) fn current_actor_role_root(token: HewLocalPidId) -> Option<HewLocalPidId> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.state.access(|state| {
        let role = state.supervisor_roles.get(&token)?;
        if role.kind != SupervisorRoleKind::Actor {
            return None;
        }
        state.supervisor_in(runtime_id, role.root)?;
        Some(role.root)
    })
}

/// The incarnation a carried target names now. A direct target's serial is its
/// own, so it names the actor whichever route slot the process had when it
/// spawned: a node that starts later, or again, still reaches it.
fn target_incarnation(target: crate::node_identity::Target) -> Option<ActorIncarnation> {
    match target {
        crate::node_identity::Target::Direct(serial) => {
            crate::lifetime::live_actors::identity_of_serial(serial.get())
        }
        crate::node_identity::Target::Role(token) => {
            crate::supervisor::current_actor_role_identity(carried_role(token.get())?)
        }
    }
}

/// Pin exactly the worker selected once by a carried semantic target.
/// The returned pin seam never resolves a replacement after selection.
pub(crate) fn with_current_target_actor<R>(
    target: crate::node_identity::Target,
    run: impl FnOnce(*mut crate::actor::HewActor) -> R,
) -> Option<R> {
    let pin = crate::lifetime::live_actors::pin_incarnation(target_incarnation(target)?)?;
    Some(run(pin.as_ptr()))
}

/// The incarnation a carried target names for observation: a direct target's
/// identity, retired or not, while handle values still name it, so a remote
/// observer reads its terminal result after the allocation is freed; or the
/// live child a role holds or last held while that child is still ending.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn observation_target(target: crate::node_identity::Target) -> Option<ActorIncarnation> {
    let crate::node_identity::Target::Role(token) = target else {
        return target_incarnation(target);
    };
    match crate::supervisor::current_actor_role(carried_role(token.get())?) {
        crate::supervisor::RoleOccupant::Occupied(incarnation) => {
            crate::lifetime::live_actors::pin_incarnation(incarnation).map(|_| incarnation)
        }
        crate::supervisor::RoleOccupant::Vacant(_) => None,
    }
}

/// Observe the stable control even after close has retired the direct route.
pub(crate) fn current_supervisor_completion(
    token: HewLocalPidId,
) -> Option<Arc<crate::actor_native::NativeActorCompletion>> {
    let handles = current_handles()?;
    let runtime_id = current_runtime_id()?;
    handles.state.access(|state| {
        if let Some(control) = state.controls.get(&token) {
            return (control.runtime_id() == runtime_id).then(|| Arc::clone(&control.completion));
        }
        // A reclaimed tree's identity lives while a handle names it.
        let identity = state.supervisors.get(&token)?;
        (identity.runtime_id == runtime_id).then(|| Arc::clone(&identity.completion))
    })
}

/// The root incarnation of the role path `owner` names, with the nested slots
/// from the root down to `owner`. The root's identity outlives its allocation
/// while a role on the path is named, and keeps its role ends.
pub(crate) fn current_role_path(owner: HewLocalPidId) -> Option<(RoleOwner, Vec<u32>)> {
    current_handles()?.role_path(current_runtime_id()?, owner)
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
pub(crate) fn resolve_current_actor(token: HewLocalPidId) -> Option<ActorIncarnation> {
    crate::lifetime::live_actors::resolve_token(admitted_actor(token)?)
}

/// Pin the actor selected by a direct handle or a stable supervised role.
/// Role resolution carries the selected incarnation across the pin seam.
pub(crate) fn with_current_actor<R>(
    token: HewLocalPidId,
    f: impl FnOnce(*mut crate::actor::HewActor) -> R,
) -> Option<R> {
    let token = admitted_actor(token)?;
    let pin = crate::lifetime::live_actors::pin_actor(token).or_else(|| {
        crate::lifetime::live_actors::pin_incarnation(
            crate::supervisor::current_actor_role_identity(token)?,
        )
    })?;
    Some(f(pin.as_ptr()))
}

/// Resolve an observation target even after its allocation has been reclaimed.
pub(crate) fn resolve_current_observation_actor(token: HewLocalPidId) -> Option<ActorIncarnation> {
    crate::lifetime::live_actors::observe_token(token)
}

/// Resolve the actor incarnation selected now by a direct handle or actor
/// role. An empty role is still a valid observation target and retains its
/// stable role token for the immediate terminal notification.
pub(crate) fn resolve_current_observed_target(token: HewLocalPidId) -> Option<ObservedActorTarget> {
    let token = admitted_actor(token)?;
    if let Some(target) = resolve_current_observation_actor(token) {
        return Some(ObservedActorTarget::Actor(target));
    }
    let (_, slot) = current_actor_role_owner_slot(token)?;
    if slot.nested {
        return None;
    }
    // An empty role names the child that last held it only while that child
    // is still ending: an observation made then answers as one made before
    // the slot emptied.
    let incarnation = match crate::supervisor::current_actor_role(token) {
        crate::supervisor::RoleOccupant::Occupied(incarnation) => Some(incarnation),
        crate::supervisor::RoleOccupant::Vacant(_) => None,
    };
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

        let down = crate::monitor::HewDownMessage::role(
            17,
            token,
            crate::monitor::TerminalMonitorReason::stopped(),
        );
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
        assert_eq!(last.actor_address(), None);
        assert_eq!(allocate_from(&next), None);
        assert_eq!(
            next.load(std::sync::atomic::Ordering::Relaxed),
            HewLocalPidId::ACTOR_TAG
        );
    }

    #[test]
    fn actor_tokens_carry_their_address_disjoint_from_counted_identities() {
        let token = HewLocalPidId::for_actor_address(0x1234);
        assert_eq!(token.actor_address(), Some(0x1234));
        assert_eq!(HewLocalPidId::from_usize(token.as_usize()), token);
        assert_ne!(token, HewLocalPidId::INVALID);
        let counted = allocate().expect("counted identity");
        assert_eq!(counted.actor_address(), None);
        assert_eq!(HewLocalPidId::INVALID.actor_address(), None);
    }

    fn reserve_and_publish(
        publication: &LocalHandlePublication<'_>,
        actors: &LiveActors,
    ) -> Result<HewLocalPidId, LocalHandleError> {
        let reservation = actors.reserve().expect("identity slot");
        let id = crate::pid::hew_pid_make(0, reservation.serial);
        publication.register_actor(actors, reservation, id, None)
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

    /// A standalone authority with one registered supervisor and the
    /// program's first handle value to it.
    fn registered_supervisor(handles: &LocalHandles) -> HewLocalPidId {
        let publication = handles.begin_publication().expect("publication lease");
        let token = publication
            .register_supervisor(RuntimeId::DEFAULT, ptr::dangling_mut(), Arc::default())
            .expect("supervisor identity");
        drop(publication);
        assert!(handles.state.access(|state| state.retain(token)));
        token
    }

    fn mint(
        handles: &LocalHandles,
        owner: HewLocalPidId,
        slot: u32,
        kind: SupervisorRoleKind,
    ) -> Option<HewLocalPidId> {
        // The mint consumes an owned owner value, as compiled code passes one.
        handles.state.access(|state| state.retain(owner));
        handles.supervisor_role_owner(RuntimeId::DEFAULT, owner, slot, kind)
    }

    fn release(handles: &LocalHandles, token: HewLocalPidId) -> bool {
        handles.state.access(|state| state.release(token))
    }

    fn retire(handles: &LocalHandles, token: HewLocalPidId) {
        let control = handles
            .state
            .access(|state| Arc::clone(&state.controls[&token]));
        handles.retire_supervisor_route(&control);
        handles.remove_supervisor_control(&control);
    }

    #[test]
    fn a_named_role_reaches_its_root_ends_after_the_root_is_reclaimed() {
        let handles = LocalHandles::new();
        let ends = Arc::new(crate::supervisor::RoleBook::default());
        let publication = handles.begin_publication().expect("publication lease");
        let sup = publication
            .register_supervisor(RuntimeId::DEFAULT, ptr::dangling_mut(), Arc::clone(&ends))
            .expect("supervisor identity");
        drop(publication);
        assert!(handles.state.access(|state| state.retain(sup)));
        let inner = mint(&handles, sup, 1, SupervisorRoleKind::Supervisor).unwrap();
        let owner = mint(&handles, inner, 2, SupervisorRoleKind::Supervisor).unwrap();
        let path = |owner| {
            handles
                .role_path(RuntimeId::DEFAULT, owner)
                .map(|(root, path)| (root.token, Arc::ptr_eq(&root.book, &ends), path))
        };
        assert_eq!(path(owner), Some((sup, true, vec![1, 2])));
        assert_eq!(path(sup), Some((sup, true, Vec::new())));

        retire(&handles, sup);
        assert!(release(&handles, sup));
        assert!(release(&handles, inner));
        assert_eq!(
            path(owner),
            Some((sup, true, vec![1, 2])),
            "a named role keeps its path and its root's ends"
        );
        assert!(release(&handles, owner));
        assert_eq!(path(owner), None, "the last release reclaims the path");
    }

    #[test]
    fn roles_stay_canonical_while_their_root_route_is_open() {
        let handles = LocalHandles::new();
        let sup = registered_supervisor(&handles);
        let worker = mint(&handles, sup, 0, SupervisorRoleKind::Actor).unwrap();
        let inner = mint(&handles, sup, 1, SupervisorRoleKind::Supervisor).unwrap();
        let leaf = mint(&handles, inner, 0, SupervisorRoleKind::Actor).unwrap();
        assert_ne!(worker, leaf, "a nested role is its own identity");

        // No handle value names a role any more, yet an open root keeps each
        // canonical: a remote export or carried target may still name it.
        for role in [worker, leaf, inner] {
            assert!(release(&handles, role));
        }
        assert_eq!(handles.identity_counts(), (1, 3));
        assert_eq!(
            mint(&handles, sup, 0, SupervisorRoleKind::Actor),
            Some(worker)
        );
        assert_eq!(
            mint(&handles, inner, 0, SupervisorRoleKind::Actor),
            Some(leaf)
        );
        assert!(release(&handles, worker));
        assert!(release(&handles, leaf));
        assert!(release(&handles, sup));
        assert_eq!(
            handles.identity_counts(),
            (1, 3),
            "an open route keeps its identity"
        );
    }

    #[test]
    fn a_retired_supervisor_and_its_roles_go_with_their_last_references() {
        let handles = LocalHandles::new();
        let sup = registered_supervisor(&handles);
        let worker = mint(&handles, sup, 0, SupervisorRoleKind::Actor).unwrap();
        let inner = mint(&handles, sup, 1, SupervisorRoleKind::Supervisor).unwrap();
        let leaf = mint(&handles, inner, 0, SupervisorRoleKind::Actor).unwrap();
        let unheld = mint(&handles, sup, 2, SupervisorRoleKind::Actor).unwrap();
        assert!(release(&handles, unheld));
        assert!(release(&handles, inner));

        // Retirement reclaims the role no value names. The held leaf keeps
        // its owner chain, and the held direct role keeps the supervisor.
        retire(&handles, sup);
        assert_eq!(handles.identity_counts(), (1, 3));
        assert_eq!(
            mint(&handles, sup, 0, SupervisorRoleKind::Actor),
            Some(worker),
            "a stopped supervisor's held role keeps its identity"
        );
        assert!(release(&handles, worker));
        assert_ne!(
            mint(&handles, sup, 2, SupervisorRoleKind::Actor),
            Some(unheld),
            "a reclaimed role's token is never reissued"
        );

        // Releasing the leaf reclaims it and then its unheld nested owner.
        assert!(release(&handles, leaf));
        assert_eq!(handles.identity_counts(), (1, 2));
        for token in [worker, sup] {
            assert!(release(&handles, token));
        }
        let late = handles.state.access(|state| {
            *state
                .supervisor_role_tokens
                .get(&(sup, 2, SupervisorRoleKind::Actor))
                .expect("the late role")
        });
        assert!(release(&handles, late));
        assert_eq!(handles.identity_counts(), (0, 0));

        // Every stale token fails closed and changes nothing.
        for token in [sup, worker, inner, leaf, unheld, late] {
            assert!(!release(&handles, token));
            assert!(!handles.state.access(|state| state.retain(token)));
        }
        assert_eq!(mint(&handles, sup, 0, SupervisorRoleKind::Actor), None);
        assert!(handles.pin_supervisor(RuntimeId::DEFAULT, sup).is_none());
    }

    #[test]
    fn supervisor_churn_keeps_identity_storage_bounded() {
        let handles = LocalHandles::new();
        for _ in 0..2_000 {
            let sup = registered_supervisor(&handles);
            let roles: Vec<_> = (0..4)
                .map(|slot| mint(&handles, sup, slot, SupervisorRoleKind::Actor).unwrap())
                .collect();
            retire(&handles, sup);
            for role in roles {
                assert!(release(&handles, role));
            }
            assert!(release(&handles, sup));
            assert_eq!(handles.identity_counts(), (0, 0));
        }
        handles.state.access(|state| {
            assert!(state.supervisor_role_tokens.is_empty());
            assert!(state.supervisor_tokens.is_empty());
            assert!(state.controls.is_empty());
        });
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
