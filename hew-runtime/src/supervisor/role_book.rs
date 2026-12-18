//! One supervisor incarnation's role book: the ruling of each declared role,
//! written at one point (spec 5.10.1 and 5.10.3).
//!
//! Every fact a reader of a role needs is a stored value here: its ruling,
//! the incarnation its slot holds, the end `stopped(role)` waits for, a role
//! request waiting for the incarnation that returns, and the faults pending
//! under it. [`rule`] is the only function that changes a [`RoleState`];
//! [`RoleBook::write`] runs it under the book lock and wakes the book's
//! waiters once, after the write. Readers only read, so an answer is a pure
//! function of what was written before it.
//!
//! Lock order: roster, then book, then mailbox, then timer registry. A book
//! lock is never held while another book's is taken.

use std::sync::{Arc, Mutex, OnceLock};

use crate::actor_native::{EndCause, NativeWaitTarget};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::util::MutexExt;

use super::role::Ruling;
use super::ChildSlotReason;

/// The incarnation a slot holds.
#[derive(Clone, Debug)]
pub(crate) enum Occupant {
    /// An actor role's child, with the completion `stopped` waits for.
    Actor {
        actor: ActorIncarnation,
        target: Option<NativeWaitTarget>,
    },
    /// A nested role's supervisor: its token, its own book and the completion
    /// `stopped` waits for.
    Nested {
        token: HewLocalPidId,
        book: Arc<RoleBook>,
        target: Option<NativeWaitTarget>,
    },
}

impl Occupant {
    pub(crate) fn target(&self) -> Option<NativeWaitTarget> {
        match self {
            Self::Actor { target, .. } | Self::Nested { target, .. } => target.clone(),
        }
    }

    /// The actor incarnation an actor role holds.
    pub(crate) fn actor(&self) -> Option<ActorIncarnation> {
        match self {
            Self::Actor { actor, .. } => Some(*actor),
            Self::Nested { .. } => None,
        }
    }

    pub(crate) fn is(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Actor { actor: a, .. }, Self::Actor { actor: b, .. }) => a == b,
            (Self::Nested { token: a, .. }, Self::Nested { token: b, .. }) => a == b,
            _ => false,
        }
    }
}

/// One declared role.
#[derive(Debug)]
pub(crate) struct RoleState {
    /// A set member's role token is its generation across restarts. An
    /// unpublished member or one held by direct handles has no role yet.
    member: Option<HewLocalPidId>,
    ruling: Ruling,
    /// Whether the restart kind brings the role back after an end of each
    /// kind: `[stopped, terminated, crashed]`. Fixed at declaration.
    returns_after: [bool; 3],
    /// The incarnation the slot holds.
    occupant: Option<Occupant>,
    /// The incarnation that last held the slot, kept once it leaves so a role
    /// path through a vacancy still reaches it.
    last: Option<Occupant>,
    /// The end `stopped(role)` waits for: the most recent one that began.
    latest: Option<NativeWaitTarget>,
    /// A role request waiting for the incarnation that returns.
    held: Option<EndCause>,
    /// The cause of the requested end of the occupant; its ruling follows
    /// that request.
    requested: Option<EndCause>,
    /// The record of the occupant's own fault, once ruled.
    fault: Option<u64>,
    /// Faults that may take the role, until each settles: its own, and those
    /// of siblings whose strategy takes it (`true`), or a fault below a nested
    /// role (`false`), which leaves the nested incarnation in place.
    pending: Vec<(u64, bool)>,
    /// How the last occupant ended, as its end event reported it.
    ended: Option<crate::monitor::TerminalMonitorReason>,
    /// A nested role: a gone one names its supervisor's shutdown.
    nested: bool,
    /// The child's declared `stop:` bound in nanoseconds; negative for none.
    stop_ns: i64,
    /// The bound of the occupant's graceful stop, while it runs. It cuts the
    /// stop by itself; leaving the slot disarms it.
    stop: Option<super::child_stop::StopBound>,
}

impl RoleState {
    pub(crate) fn new(returns_after: [bool; 3]) -> Self {
        Self {
            member: None,
            ruling: Ruling::Live,
            returns_after,
            occupant: None,
            last: None,
            latest: None,
            held: None,
            requested: None,
            fault: None,
            pending: Vec::new(),
            ended: None,
            nested: false,
            stop_ns: -1,
            stop: None,
        }
    }

    pub(super) fn for_member(mut self) -> Self {
        self.member = Some(HewLocalPidId::INVALID);
        self
    }

    /// The role with its child's declared `stop:` bound.
    pub(crate) fn with_stop_bound(mut self, stop_ns: i64) -> Self {
        self.stop_ns = stop_ns;
        self
    }

    /// The child's declared `stop:` bound in nanoseconds; negative for none.
    pub(crate) fn stop_ns(&self) -> i64 {
        self.stop_ns
    }

    /// The cause a request with `cause` ends the occupant with: `stop: 0s`
    /// ends a stop at once.
    fn end_cause(&self, cause: EndCause) -> EndCause {
        if cause == EndCause::Stop && self.stop_ns == 0 {
            EndCause::Bound
        } else {
            cause
        }
    }

    /// The role's own ruling: a pending fault makes a running role return.
    pub(crate) fn own(&self) -> Ruling {
        if self.ruling == Ruling::Live && !self.pending.is_empty() {
            Ruling::Returning(ChildSlotReason::Restarting)
        } else {
            self.ruling
        }
    }

    /// The ruling a hop on a role path passes down: a pending fault that takes
    /// the nested role does, a fault below it does not.
    pub(crate) fn passes_down(&self) -> Option<Ruling> {
        if self.ruling != Ruling::Live {
            Some(self.ruling)
        } else if self.pending.iter().any(|&(_, taken)| taken) {
            Some(Ruling::Returning(ChildSlotReason::Restarting))
        } else {
            None
        }
    }

    pub(crate) fn occupant(&self) -> Option<&Occupant> {
        self.occupant.as_ref()
    }

    pub(crate) fn occupant_or_last(&self) -> Option<&Occupant> {
        self.occupant.as_ref().or(self.last.as_ref())
    }

    pub(crate) fn latest(&self) -> Option<&NativeWaitTarget> {
        self.latest.as_ref()
    }

    /// The record of the occupant's own fault, once ruled.
    pub(crate) fn fault(&self) -> Option<u64> {
        self.fault
    }

    /// Whether the occupant's own crash still awaits a ruling, independently
    /// of any sibling crashes that also marked this role.
    pub(super) fn fault_pending(&self) -> bool {
        self.fault
            .is_some_and(|record| self.pending.iter().any(|&(id, _)| id == record))
    }

    /// Whether the occupant's requested end is one its restart kind does not
    /// bring back, so the supervisor declines the restart whatever ended it.
    /// A request ruled gone only by a spent budget is not: the supervisor's
    /// own budget check gives up on it.
    pub(crate) fn declined(&self) -> bool {
        self.requested.is_some_and(|cause| {
            self.request_ruling(cause) != Ruling::Returning(ChildSlotReason::Restarting)
        })
    }

    /// Whether a stop asked of the role, rather than its occupant giving up
    /// with a crash, keeps it down.
    pub(crate) fn stop_declined(&self) -> bool {
        self.requested != Some(EndCause::Crash) && self.declined()
    }

    fn gone(&self) -> Ruling {
        Ruling::Gone(if self.nested {
            ChildSlotReason::SupervisorShutdown
        } else {
            ChildSlotReason::BudgetExhausted
        })
    }

    pub(crate) fn is_held(&self) -> bool {
        self.held.is_some()
    }

    /// The ruling a request with `cause` gives the role.
    fn request_ruling(&self, cause: EndCause) -> Ruling {
        let returns = match cause {
            EndCause::Terminate => self.returns_after[1],
            EndCause::Crash => self.returns_after[2],
            EndCause::Stop | EndCause::OwnStop | EndCause::Bound | EndCause::Stall => {
                self.returns_after[0]
            }
        };
        if returns {
            Ruling::Returning(ChildSlotReason::Restarting)
        } else {
            self.gone()
        }
    }
}

/// How the supervisor ruled a role whose occupant ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Outcome {
    /// The role comes back now.
    Restart,
    /// The role comes back after a delay (`BackoffDelay` or `CircuitOpen`).
    Delay(ChildSlotReason),
    /// The role does not come back.
    Declined,
}

/// What changes a role. Each is written at one site (design 11.2).
pub(crate) enum Event {
    /// An incarnation is stored in the slot.
    Installed(Occupant),
    /// An end of `target` was requested with `cause`; `budget` is whether the
    /// supervisor's restart budget lets the role return.
    EndRequested {
        target: Occupant,
        cause: EndCause,
        budget: bool,
    },
    /// `target` faulted with `record`; `returns` is the restart kind, budget
    /// and strategy applied to the crash.
    Faulted {
        target: ActorIncarnation,
        record: u64,
        returns: bool,
    },
    /// A fault elsewhere may take the role until `record` settles: a sibling's
    /// whose strategy takes it (`taken`), or one below a nested role.
    Marked { record: u64, taken: bool },
    /// `record` reached its ruling.
    Settled(u64),
    /// The supervisor ruled the role.
    Ruled(Outcome),
    /// A request addressed to the role (11.4); `budget` is whether the
    /// supervisor's restart budget lets a running role return after it.
    Requested { cause: EndCause, budget: bool },
    /// `target` left the slot, ending as its end event reported, if one did.
    Vacated(Occupant, Option<crate::monitor::TerminalMonitorReason>),
    /// The graceful stop of `target` is bounded by `bound`.
    Bounded {
        target: ActorIncarnation,
        bound: super::child_stop::StopBound,
    },
    /// A teardown or group restart takes the occupant's stop over.
    StopTaken,
    /// A group restart is taking this occupant and its stop bound.
    GroupStop(Outcome),
    /// The program's end arrived: a stop held behind a restart below this
    /// running nested role applies now (spec 5.3).
    EndArrived,
}

/// The side effects a write leaves to run after the book lock is dropped.
#[derive(Default)]
pub(crate) struct Effects {
    /// End this occupant with this cause: a held request applies to it.
    pub(crate) end: Option<(Occupant, EndCause)>,
    /// The role's armed restart is cancelled.
    pub(crate) cancel_restart: bool,
    /// The bound of a stop under way that a teardown or group restart takes
    /// over.
    pub(crate) stop: Option<super::child_stop::StopBound>,
}

/// The only writer of a [`RoleState`].
pub(crate) fn rule(state: &mut RoleState, event: Event) -> Effects {
    let mut effects = Effects::default();
    let gone = matches!(state.ruling, Ruling::Gone(_));
    match event {
        Event::Installed(occupant) => installed(state, occupant, gone, &mut effects),
        Event::EndRequested {
            target,
            cause,
            budget,
        } => {
            if !state.occupant.as_ref().is_some_and(|held| held.is(&target)) {
                return effects;
            }
            if state.latest.is_none() || state.requested.is_none() {
                state.latest = target.target();
            }
            if state.requested.is_some() || state.fault.is_some() || state.ruling != Ruling::Live {
                return effects;
            }
            state.requested = Some(cause);
            state.ruling = if budget {
                state.request_ruling(cause)
            } else {
                state.gone()
            };
            effects.end = Some((target, cause));
        }
        Event::Faulted {
            target,
            record,
            returns,
        } => faulted(state, target, record, returns),
        Event::Marked { record, taken } => {
            if !gone && !state.pending.iter().any(|&(pending, _)| pending == record) {
                state.pending.push((record, taken));
            }
        }
        Event::Settled(record) => settled(state, record, &mut effects),
        Event::Ruled(outcome) => ruled(state, outcome, gone, &mut effects),
        Event::Requested { cause, budget } => requested(state, cause, budget, &mut effects),
        Event::Vacated(target, ended) => {
            if state.occupant.as_ref().is_some_and(|held| held.is(&target)) {
                state.occupant = None;
                state.stop = None;
                state.ended = ended;
                if let Some(left) = target.target() {
                    state.latest = Some(left);
                }
            }
        }
        Event::Bounded { target, bound } => {
            if state.stop.is_none()
                && state.occupant.as_ref().and_then(Occupant::actor) == Some(target)
            {
                state.stop = Some(bound);
            }
        }
        Event::GroupStop(outcome) => {
            ruled(state, outcome, gone, &mut effects);
            effects.stop = state.stop.take();
            let cause = state.end_cause(EndCause::Stop);
            effects.end = state.occupant.clone().map(|occupant| (occupant, cause));
        }
        Event::StopTaken => effects.stop = state.stop.take(),
        Event::EndArrived => {
            if state.nested && state.ruling == Ruling::Live {
                apply_held(state, &mut effects);
            }
        }
    }
    effects
}

/// Apply the same decision whether the occupant has left or the group
/// is about to take it down.
fn ruled(state: &mut RoleState, outcome: Outcome, gone: bool, effects: &mut Effects) {
    match outcome {
        Outcome::Restart if !gone => {
            state.ruling = Ruling::Returning(ChildSlotReason::Restarting);
        }
        Outcome::Delay(reason) if !gone => {
            state.ruling = Ruling::Returning(reason);
            if let Some(cause) = state.held.take() {
                effects.cancel_restart = settle_at_delay(state, cause);
            }
        }
        Outcome::Restart | Outcome::Delay(_) => {}
        Outcome::Declined => {
            if !gone {
                state.ruling = state.gone();
            }
            state.held = None;
        }
    }
}

/// Install an occupant: a gone role stops it at once, and a held request
/// applies to it.
fn installed(state: &mut RoleState, occupant: Occupant, gone: bool, effects: &mut Effects) {
    state.latest = state.latest.take().or_else(|| occupant.target());
    state.occupant = Some(occupant.clone());
    state.last = Some(occupant.clone());
    state.requested = None;
    state.fault = None;
    if gone {
        // Nothing brings a gone role back: an incarnation installed
        // over it is stopped at once.
        let held = state.held.take().unwrap_or(EndCause::Stop);
        let cause = state.end_cause(held);
        effects.end = Some((occupant, cause));
        return;
    }
    state.ruling = Ruling::Live;
    if let Some(cause) = state.held.take() {
        state.latest = state.occupant.as_ref().and_then(Occupant::target);
        state.ruling = state.request_ruling(cause);
        state.requested = Some(cause);
        let cause = state.end_cause(cause);
        effects.end = state.occupant.clone().map(|occupant| (occupant, cause));
    }
}

/// Apply a role request: it ends a live occupant, settles at a restart delay
/// (QL2), or is held while the role returns.
fn requested(state: &mut RoleState, cause: EndCause, budget: bool, effects: &mut Effects) {
    // A nested supervisor restarting children below it is still running: a
    // terminate is never held behind that restart, and cuts it (spec 5.3).
    let cuts = cause == EndCause::Terminate && state.nested && state.passes_down().is_none();
    match state.own() {
        Ruling::Gone(_) => {}
        Ruling::Live | Ruling::Returning(ChildSlotReason::Restarting)
            if state.occupant.is_some() && (state.own() == Ruling::Live || cuts) =>
        {
            state.held = None;
            state.latest = state.occupant.as_ref().and_then(Occupant::target);
            state.requested = Some(cause);
            state.ruling = if budget {
                state.request_ruling(cause)
            } else {
                state.gone()
            };
            let cause = state.end_cause(cause);
            effects.end = state.occupant.clone().map(|occupant| (occupant, cause));
        }
        Ruling::Returning(ChildSlotReason::BackoffDelay | ChildSlotReason::CircuitOpen) => {
            effects.cancel_restart = settle_at_delay(state, cause);
        }
        Ruling::Live | Ruling::Returning(_) => {
            state.held = Some(match (state.held, cause) {
                (Some(EndCause::Terminate), _) | (_, EndCause::Terminate) => EndCause::Terminate,
                _ => cause,
            });
        }
    }
}

/// Record the occupant's fault: the role returns when the fault settles,
/// unless a requested end already ruled it.
fn faulted(state: &mut RoleState, target: ActorIncarnation, record: u64, returns: bool) {
    if state.fault.is_some() {
        return;
    }
    let held = state.occupant.as_ref().and_then(Occupant::actor);
    if held != Some(target) {
        // A restart in flight took the slot before the crash reached its
        // frame: the role is already ruled, and the record stays with the
        // incarnation that left so its end carries it.
        if held.is_none() && state.last.as_ref().and_then(Occupant::actor) == Some(target) {
            state.fault = Some(record);
        }
        return;
    }
    state.fault = Some(record);
    if state.requested.is_none() {
        state.latest = state.occupant.as_ref().and_then(Occupant::target);
        // The role returns when its fault settles, which is after
        // every role the strategy takes is back, not at its own
        // install.
        if !state.pending.iter().any(|&(pending, _)| pending == record) {
            state.pending.push((record, true));
        }
    }
    // A requested end keeps its ruling (D633(1)).
    if state.requested.is_none() && state.ruling == Ruling::Live {
        state.ruling = if returns {
            Ruling::Returning(ChildSlotReason::Restarting)
        } else {
            state.gone()
        };
    }
}

/// Settle a pending mark: once none remain, a held request applies.
fn settled(state: &mut RoleState, record: u64, effects: &mut Effects) {
    state.pending.retain(|&(pending, _)| pending != record);
    if state.pending.is_empty() && state.ruling == Ruling::Live {
        apply_held(state, effects);
    }
}

/// Apply a request held while the running occupant's restarts settled.
fn apply_held(state: &mut RoleState, effects: &mut Effects) {
    if state.occupant.is_none() || state.requested.is_some() {
        return;
    }
    if let Some(cause) = state.held.take() {
        state.latest = state.occupant.as_ref().and_then(Occupant::target);
        state.requested = Some(cause);
        state.ruling = state.request_ruling(cause);
        let cause = state.end_cause(cause);
        effects.end = state.occupant.clone().map(|occupant| (occupant, cause));
    }
}

/// Settle a role request that meets a restart delay (QL2): a role that a
/// request does not bring back is gone and its armed restart is cancelled; a
/// permanent role keeps its delayed return and the request is dropped.
fn settle_at_delay(state: &mut RoleState, cause: EndCause) -> bool {
    if state.request_ruling(cause) == Ruling::Returning(ChildSlotReason::Restarting) {
        return false;
    }
    state.ruling = state.gone();
    true
}

/// Which slot space a role is in.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Slot {
    pub(crate) index: u32,
    pub(crate) nested: bool,
    /// Only handle-based access carries a generation. Internal supervisor
    /// events already address the current occupant by incarnation.
    generation: HewLocalPidId,
}

impl Slot {
    pub(crate) const fn actor(index: u32) -> Self {
        Self::new(index, false)
    }

    pub(crate) const fn nested(index: u32) -> Self {
        Self::new(index, true)
    }

    pub(crate) const fn new(index: u32, nested: bool) -> Self {
        Self {
            index,
            nested,
            generation: HewLocalPidId::INVALID,
        }
    }

    pub(crate) const fn through(mut self, token: HewLocalPidId) -> Self {
        self.generation = token;
        self
    }

    pub(crate) fn retired_end(self) -> Option<crate::monitor::TerminalMonitorReason> {
        crate::lifetime::local_handles::retired_member_end(self.generation)
    }

    fn matches(self, state: &RoleState) -> bool {
        self.generation == HewLocalPidId::INVALID
            || state.member.is_none_or(|member| member == self.generation)
    }
}

#[derive(Default, Debug)]
pub(crate) struct Roles {
    actors: Vec<RoleState>,
    /// Published set members indexed by actor slot. The book outlives start
    /// admission, so a sibling can still observe membership during teardown.
    membership: Vec<Option<usize>>,
    member_counts: Vec<i64>,
    nested: Vec<RoleState>,
    /// The owner, a top-level supervisor whose stop waits for a crash's
    /// restart to settle (spec 5.3): the write that settles it signals the
    /// owner to apply the stop.
    held_stop: Option<HewLocalPidId>,
}

impl Roles {
    fn unpublish_member(&mut self, index: usize) {
        if let Some(set) = self.membership.get_mut(index).and_then(Option::take) {
            self.member_counts[set] -= 1;
        }
    }

    pub(crate) fn get(&self, slot: Slot) -> Option<&RoleState> {
        let roles = if slot.nested {
            &self.nested
        } else {
            &self.actors
        };
        roles
            .get(slot.index as usize)
            .filter(|state| slot.matches(state))
    }

    /// Whether a crash's restart is still settling for any role: a role
    /// holds a mark and returns now. One gone, or waiting out a backoff delay
    /// or an open circuit, does not, as a role request finds it (`requested`).
    pub(crate) fn restarting(&self) -> bool {
        self.actors.iter().chain(&self.nested).any(|state| {
            !state.pending.is_empty()
                && state.own() == Ruling::Returning(ChildSlotReason::Restarting)
        })
    }

    fn get_mut(&mut self, slot: Slot) -> Option<&mut RoleState> {
        let roles = if slot.nested {
            &mut self.nested
        } else {
            &mut self.actors
        };
        roles
            .get_mut(slot.index as usize)
            .filter(|state| slot.matches(state))
    }
}

/// The one end ruling observed by both role readers and mailbox admission.
/// A child keeps only its ancestry alive. Links point up and never retain
/// a roster, a role book or an actor. A nested supervisor can acquire its
/// parent after its own children have started.
#[derive(Debug, Default)]
pub(crate) struct TreeEnd {
    parent: OnceLock<Arc<Self>>,
    ruling: OnceLock<Ruling>,
}

impl TreeEnd {
    fn ancestors(&self) -> impl Iterator<Item = &Self> {
        std::iter::successors(Some(self), |entry| entry.parent.get().map(Arc::as_ref))
    }

    pub(crate) fn outermost(&self) -> Option<&Self> {
        self.ancestors()
            .filter(|tree| tree.ruling.get().is_some())
            .last()
    }

    pub(super) fn can_adopt(&self, child: &Self) -> bool {
        child.parent.get().is_none() && !self.inside(child)
    }

    pub(crate) fn inside(&self, owner: &Self) -> bool {
        self.ancestors().any(|tree| std::ptr::eq(tree, owner))
    }
}

/// The roles of one supervisor incarnation.
#[derive(Default, Debug)]
pub(crate) struct RoleBook {
    roles: Mutex<Roles>,
    /// The ruling of the owner's own end, once it began.
    pub(super) end: Arc<TreeEnd>,
    /// Role observers, woken once after every write.
    wakers: crate::wake::ReadinessRegistrations,
    /// Stable declaration-to-slot projection, retained after the owner stops.
    pub(super) declarations: OnceLock<Vec<Option<u32>>>,
}

impl RoleBook {
    /// Publish only an adopted member. Restarting the same role retains its
    /// place until a terminal ruling or the end of its supervisor's stop.
    pub(super) fn publish_member(&self, index: usize, set: usize) {
        let mut roles = self.roles.lock_or_recover();
        if matches!(roles.actors[index].own(), Ruling::Gone(_)) {
            return;
        }
        if index >= roles.membership.len() {
            roles.membership.resize(index + 1, None);
        }
        if set >= roles.member_counts.len() {
            roles.member_counts.resize(set + 1, 0);
        }
        debug_assert!(roles.membership[index].is_none());
        roles.membership[index] = Some(set);
        roles.member_counts[set] += 1;
    }

    pub(super) fn member_count(&self, set: usize) -> i64 {
        self.read(|roles| roles.member_counts.get(set).copied().unwrap_or(0))
    }

    pub(super) fn finish_member_stop(&self, index: usize) {
        self.roles.lock_or_recover().unpublish_member(index);
    }

    /// A role waiting for a restart may have no occupant to stop individually.
    pub(super) fn finish_sets(&self) {
        let mut roles = self.roles.lock_or_recover();
        roles.membership.clear();
        roles.member_counts.clear();
    }

    /// Declare one more role and return its index.
    pub(crate) fn declare(&self, nested: bool, state: RoleState) -> u32 {
        let mut roles = self.roles.lock_or_recover();
        let list = if nested {
            &mut roles.nested
        } else {
            &mut roles.actors
        };
        list.push(RoleState { nested, ..state });
        u32::try_from(list.len() - 1).unwrap_or(u32::MAX)
    }

    /// Bind a stable handle to this member before returning it to the caller.
    pub(super) fn bind_member(&self, index: usize, token: HewLocalPidId) {
        self.roles.lock_or_recover().actors[index].member = Some(token);
    }

    /// Recycle a spent slot. An outstanding handle retains only its terminal
    /// observation, never the replacement's role, completion or control.
    pub(super) fn replace_member(&self, index: usize, state: RoleState) {
        let mut roles = self.roles.lock_or_recover();
        roles.unpublish_member(index);
        let old = &roles.actors[index];
        if let Some(token) = old.member.filter(|token| *token != HewLocalPidId::INVALID) {
            let ended = old
                .latest
                .as_ref()
                .and_then(|target| target.completion.end())
                .or(old.ended)
                .unwrap_or_else(crate::monitor::TerminalMonitorReason::stopped);
            crate::lifetime::local_handles::retire_current_member_role(token, ended);
        }
        roles.actors[index] = state;
    }

    /// Remove actor role `index`, moving the last role into its place, as the
    /// roster does.
    pub(crate) fn swap_remove_actor(&self, index: u32) {
        let mut roles = self.roles.lock_or_recover();
        if (index as usize) < roles.actors.len() {
            roles.actors.swap_remove(index as usize);
        }
    }

    /// Write `event` to `slot`, then wake the book's observers once.
    pub(crate) fn write(&self, slot: Slot, event: Event) -> Effects {
        let mut roles = self.roles.lock_or_recover();
        let effects = roles
            .get_mut(slot)
            .map(|state| {
                if let Event::Installed(Occupant::Nested { book, .. }) = &event {
                    let parent = book.end.parent.get_or_init(|| Arc::clone(&self.end));
                    debug_assert!(Arc::ptr_eq(parent, &self.end));
                }
                let effects = rule(state, event);
                // A nested occupant may be stopped by a group decision
                // or a held request. Publish its actual ruling before a
                // reader sees the parent change. A pending fault alone
                // leaves the occupant running.
                if let Some(Occupant::Nested { book, .. }) = &state.occupant {
                    if state.ruling != Ruling::Live {
                        book.begin_ending(state.ruling);
                    }
                }
                effects
            })
            .unwrap_or_default();
        if !slot.nested
            && roles
                .get(slot)
                .is_some_and(|state| matches!(state.own(), Ruling::Gone(_)))
        {
            roles.unpublish_member(slot.index as usize);
        }
        let settled_stop = roles
            .held_stop
            .filter(|_| !roles.restarting())
            .inspect(|_| roles.held_stop = None);
        // An incarnation a request applies to stops admitting before any
        // reader is woken to the ruling that follows the request.
        if let Some((Occupant::Actor { actor, .. }, cause)) = &effects.end {
            if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(*actor) {
                // SAFETY: the pin keeps the incarnation live.
                unsafe { crate::actor::close_for_end(pin.as_ptr(), *cause) };
            }
        }
        drop(roles);
        self.wakers.notify();
        if let Some(owner) = settled_stop {
            super::signal_group_restart(owner);
        }
        effects
    }

    /// Hold a stop of the owner `token` while a crash's restart settles:
    /// whether one does. The write that settles the last signals the owner.
    pub(crate) fn hold_stop(&self, token: HewLocalPidId) -> bool {
        let mut roles = self.roles.lock_or_recover();
        let restarting = roles.restarting();
        if restarting {
            roles.held_stop = Some(token);
        }
        restarting
    }

    /// How many nested supervisor roles the book holds.
    pub(crate) fn nested_roles(&self) -> u32 {
        u32::try_from(self.roles.lock_or_recover().nested.len()).unwrap_or(u32::MAX)
    }

    /// Forget a held stop that its owner applied.
    pub(crate) fn release_stop(&self) {
        self.roles.lock_or_recover().held_stop = None;
    }

    /// The nested supervisor `token` that `slot` holds, as the book recorded
    /// it at install: the roster's pointer to it is a cached address, not a
    /// lifetime.
    pub(crate) fn nested_occupant(&self, slot: Slot, token: HewLocalPidId) -> Option<Occupant> {
        let roles = self.roles.lock_or_recover();
        roles
            .get(slot)
            .and_then(RoleState::occupant)
            .filter(|occupant| matches!(occupant, Occupant::Nested { token: held, .. } if *held == token))
            .cloned()
    }

    /// Read the roles under the book lock.
    pub(crate) fn read<T>(&self, read: impl FnOnce(&Roles) -> T) -> T {
        read(&self.roles.lock_or_recover())
    }

    /// Publish the first end to readers and senders in one operation.
    pub(crate) fn begin_ending(&self, ruling: Ruling) {
        let _ = self.end.ruling.set(ruling);
    }

    pub(crate) fn ending(&self) -> Option<Ruling> {
        self.end.ruling.get().copied()
    }

    /// Wake the book's observers without a write: the supervisor's restart
    /// epoch moved.
    pub(crate) fn wake(&self) {
        self.wakers.notify();
    }

    pub(crate) fn register<T: crate::wake::WakeTarget + 'static>(&self, waker: &Arc<T>) {
        self.wakers.register(waker);
    }
}

/// What one read of a role found.
pub(crate) struct RoleView {
    /// The effective ruling: the role's own, unless a hop on its path from the
    /// root overrides it.
    pub(crate) ruling: Ruling,
    /// The role's own ruling.
    pub(crate) own: Ruling,
    pub(crate) occupant: Option<Occupant>,
    pub(crate) last: Option<Occupant>,
    pub(crate) latest: Option<NativeWaitTarget>,
    pub(crate) ended: Option<crate::monitor::TerminalMonitorReason>,
    pub(crate) held: bool,
    /// The book that holds the role, and the supervisor that keeps it.
    pub(crate) book: Arc<RoleBook>,
    pub(crate) owner: HewLocalPidId,
}

/// Read role `slot` reached from `root` through the nested slots `path`. A hop
/// overrides the role's own ruling when its owner is ending, or when its
/// nested role is being replaced or will not come back; the outermost wins.
/// `waker`, when given, is registered on every book on the way.
pub(crate) fn view<T: crate::wake::WakeTarget + 'static>(
    root: &Arc<RoleBook>,
    root_owner: HewLocalPidId,
    path: &[u32],
    slot: Slot,
    waker: Option<&Arc<T>>,
) -> Option<RoleView> {
    let mut book = Arc::clone(root);
    let mut owner = root_owner;
    let mut over = None;
    for &hop in path {
        if let Some(waker) = waker {
            book.register(waker);
        }
        over = over.or_else(|| book.ending());
        let (passes, next) = book.read(|roles| {
            let state = roles.get(Slot::nested(hop))?;
            Some((
                state.passes_down(),
                match state.occupant_or_last()? {
                    Occupant::Nested { token, book, .. } => Some((*token, Arc::clone(book))),
                    Occupant::Actor { .. } => None,
                },
            ))
        })?;
        over = over.or(passes);
        (owner, book) = next?;
    }
    if let Some(waker) = waker {
        book.register(waker);
    }
    over = over.or_else(|| book.ending());
    let (own, occupant, last, latest, ended, held) = book.read(|roles| {
        let state = roles.get(slot)?;
        Some((
            state.own(),
            state.occupant.clone(),
            state.last.clone(),
            state.latest.clone(),
            state.ended,
            state.is_held(),
        ))
    })?;
    Some(RoleView {
        ruling: over.unwrap_or(own),
        own,
        occupant,
        last,
        latest,
        ended,
        held,
        book,
        owner,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn actor(serial: u64) -> Occupant {
        Occupant::Actor {
            actor: ActorIncarnation::from_parts(serial, HewLocalPidId::INVALID),
            target: None,
        }
    }

    fn installed(transient: bool) -> RoleState {
        // A transient role returns after a terminate, not after a stop; a
        // permanent one after both.
        let mut state = RoleState::new([!transient, true, true]);
        rule(&mut state, Event::Installed(actor(1)));
        state
    }

    const RESTARTING: Ruling = Ruling::Returning(ChildSlotReason::Restarting);
    const GONE: Ruling = Ruling::Gone(ChildSlotReason::BudgetExhausted);

    #[test]
    fn gone_is_absorbing() {
        let events: [fn() -> Event; 7] = [
            || Event::Ruled(Outcome::Restart),
            || Event::Ruled(Outcome::Delay(ChildSlotReason::BackoffDelay)),
            || Event::Marked {
                record: 9,
                taken: true,
            },
            || Event::Settled(9),
            || Event::Requested {
                cause: EndCause::Stop,
                budget: true,
            },
            || Event::Faulted {
                target: ActorIncarnation::from_parts(1, HewLocalPidId::INVALID),
                record: 3,
                returns: true,
            },
            || Event::Installed(actor(2)),
        ];
        for event in events {
            let mut state = installed(true);
            rule(&mut state, Event::Ruled(Outcome::Declined));
            rule(&mut state, event());
            assert_eq!(state.own(), GONE);
        }
    }

    #[test]
    fn a_fault_never_overrides_a_request() {
        let mut state = installed(true);
        rule(
            &mut state,
            Event::EndRequested {
                target: actor(1),
                cause: EndCause::Stop,
                budget: true,
            },
        );
        assert_eq!(state.own(), GONE);
        rule(
            &mut state,
            Event::Faulted {
                target: ActorIncarnation::from_parts(1, HewLocalPidId::INVALID),
                record: 4,
                returns: true,
            },
        );
        assert_eq!(state.own(), GONE, "D633(1): the request keeps its ruling");
    }

    #[test]
    fn a_fault_rules_a_running_role_once() {
        let mut state = installed(true);
        let fault = |returns| Event::Faulted {
            target: ActorIncarnation::from_parts(1, HewLocalPidId::INVALID),
            record: 5,
            returns,
        };
        rule(&mut state, fault(true));
        assert_eq!(state.own(), RESTARTING);
        rule(&mut state, fault(false));
        assert_eq!(state.own(), RESTARTING, "a second fault does nothing");
        let mut other = installed(true);
        rule(
            &mut other,
            Event::Faulted {
                target: ActorIncarnation::from_parts(7, HewLocalPidId::INVALID),
                record: 6,
                returns: false,
            },
        );
        assert_eq!(other.own(), Ruling::Live, "an old incarnation's fault");
    }

    #[test]
    fn a_held_request_applies_at_installed() {
        let mut state = installed(true);
        rule(
            &mut state,
            Event::Faulted {
                target: ActorIncarnation::from_parts(1, HewLocalPidId::INVALID),
                record: 5,
                returns: true,
            },
        );
        assert!(rule(
            &mut state,
            Event::Requested {
                cause: EndCause::Stop,
                budget: true,
            }
        )
        .end
        .is_none());
        assert!(state.is_held());
        rule(&mut state, Event::Ruled(Outcome::Restart));
        rule(&mut state, Event::Vacated(actor(1), None));
        let effects = rule(&mut state, Event::Installed(actor(2)));
        assert_eq!(effects.end.map(|(_, cause)| cause), Some(EndCause::Stop));
        assert!(!state.is_held());
        assert_eq!(state.own(), GONE, "a stopped transient role");
    }

    #[test]
    fn a_held_request_settles_at_a_delay() {
        for (transient, after) in [
            (true, GONE),
            (false, Ruling::Returning(ChildSlotReason::BackoffDelay)),
        ] {
            let mut state = installed(transient);
            rule(
                &mut state,
                Event::Faulted {
                    target: ActorIncarnation::from_parts(1, HewLocalPidId::INVALID),
                    record: 5,
                    returns: true,
                },
            );
            rule(
                &mut state,
                Event::Requested {
                    cause: EndCause::Stop,
                    budget: true,
                },
            );
            let effects = rule(
                &mut state,
                Event::Ruled(Outcome::Delay(ChildSlotReason::BackoffDelay)),
            );
            assert_eq!(effects.cancel_restart, transient);
            assert!(!state.is_held());
            assert_eq!(state.own(), after);
        }
    }

    #[test]
    fn a_request_during_a_delay_settles_at_once() {
        let mut state = installed(true);
        rule(
            &mut state,
            Event::Ruled(Outcome::Delay(ChildSlotReason::CircuitOpen)),
        );
        let effects = rule(
            &mut state,
            Event::Requested {
                cause: EndCause::Stop,
                budget: true,
            },
        );
        assert!(effects.cancel_restart);
        assert_eq!(state.own(), GONE);
    }

    #[test]
    fn a_mark_returns_a_running_role_until_it_settles() {
        let mut state = installed(true);
        rule(
            &mut state,
            Event::Marked {
                record: 7,
                taken: false,
            },
        );
        assert_eq!(state.own(), RESTARTING);
        assert_eq!(
            state.passes_down(),
            None,
            "a fault below a nested role does not pass down"
        );
        rule(
            &mut state,
            Event::Marked {
                record: 8,
                taken: true,
            },
        );
        assert_eq!(
            state.passes_down(),
            Some(RESTARTING),
            "a fault whose strategy takes the role passes down"
        );
        rule(&mut state, Event::Settled(7));
        rule(
            &mut state,
            Event::Requested {
                cause: EndCause::Terminate,
                budget: true,
            },
        );
        assert!(state.is_held());
        let effects = rule(&mut state, Event::Settled(8));
        assert_eq!(
            effects.end.map(|(_, cause)| cause),
            Some(EndCause::Terminate)
        );
        assert_eq!(
            state.own(),
            RESTARTING,
            "a terminated transient role returns"
        );
    }

    #[test]
    fn a_live_request_ends_the_occupant() {
        let mut state = installed(false);
        let effects = rule(
            &mut state,
            Event::Requested {
                cause: EndCause::Stop,
                budget: true,
            },
        );
        assert_eq!(effects.end.map(|(_, cause)| cause), Some(EndCause::Stop));
        assert_eq!(state.own(), RESTARTING, "a permanent role returns");
        rule(&mut state, Event::Vacated(actor(1), None));
        assert!(state.occupant().is_none());
    }
}
