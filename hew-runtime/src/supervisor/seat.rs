//! The role an actor or nested supervisor fills, kept with its completion so
//! its crash and its end reach the role from whichever thread they happen on.

use std::sync::atomic::{fence, AtomicU8, Ordering};
use std::sync::{Arc, OnceLock};

use super::role_book::Roles;
use super::tree::{Orders, Tree};
use super::{HewSupervisor, Slot, SupervisorRoster};
use crate::actor_native::NativeActorCompletion;
use crate::exit_status::FaultRecord;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::TerminalMonitorReason;
use crate::supervision::{Answer, Event, FaultId, NodeId, Occupant, Request, RoleIx};
use crate::util::MutexExt as _;

/// A role whose next incarnation is being constructed.
#[derive(Clone, Debug)]
pub(crate) struct Berth {
    tree: Arc<Tree>,
    node: NodeId,
    pub(super) role: RoleIx,
    pub(super) slot: Slot,
    /// The role's `stop:` bound, negative for none.
    pub(crate) stop_ns: i64,
    /// Live while anything it constructs has yet to finish.
    supervisor: *mut HewSupervisor,
}

// SAFETY: the supervisor waits for what it constructs, and the pointer is
// read only by that construction; the rest is shared data.
unsafe impl Send for Berth {}
// SAFETY: as above.
unsafe impl Sync for Berth {}

impl HewSupervisor {
    /// The place of the next incarnation of `role`.
    pub(super) fn berth(&self, role: RoleIx, slot: Slot, stop_ns: i64) -> Berth {
        Berth {
            tree: Arc::clone(&self.book.tree),
            node: self.book.node,
            role,
            slot,
            stop_ns,
            supervisor: std::ptr::from_ref(self).cast_mut(),
        }
    }
}

impl Berth {
    pub(super) fn tree(&self) -> &Arc<Tree> {
        &self.tree
    }

    pub(super) fn node(&self) -> NodeId {
        self.node
    }

    /// The control of the supervisor whose role this is.
    pub(super) fn control(&self) -> Option<Arc<crate::lifetime::local_handles::SupervisorControl>> {
        crate::lifetime::local_handles::current_supervisor_control(super::tree::token_of(
            self.node.0,
        ))
    }

    /// The role's path, as a crash report names it.
    pub(crate) fn path(&self) -> String {
        super::lifecycle::role_label(self.supervisor, self.slot).path
    }

    /// The seat of the incarnation `token`.
    pub(super) fn seat(self, token: HewLocalPidId) -> Seat {
        Seat {
            berth: self,
            token,
            fault: OnceLock::new(),
        }
    }
}

/// One incarnation's place in its supervisor, set once on its completion: a
/// nested supervisor's as it is made, an actor's as it is installed.
#[derive(Debug)]
pub(crate) struct Seat {
    berth: Berth,
    pub(crate) token: HewLocalPidId,
    fault: OnceLock<FaultRecord>,
}

impl std::ops::Deref for Seat {
    type Target = Berth;

    fn deref(&self) -> &Berth {
        &self.berth
    }
}

/// What has been reported of an incarnation. Its end is reported once it has
/// also been installed, by whichever comes second: a child can end before its
/// supervisor takes it in.
#[derive(Debug, Default)]
pub(crate) struct Arrivals(AtomicU8);

#[derive(Clone, Copy, Debug)]
#[repr(u8)]
pub(crate) enum Arrival {
    Installed = 1,
    Ended = 2,
}

/// It crashed before it had a seat.
const CRASHED: u8 = 4;
/// Runtime cleanup freed its supervisor first, so nothing hears of it.
const DETACHED: u8 = 8;

impl Arrivals {
    /// Record `arrival`; true when the other one came first.
    pub(crate) fn meets(&self, arrival: Arrival) -> bool {
        let before = self.0.fetch_or(arrival as u8, Ordering::SeqCst);
        if before & DETACHED != 0 {
            return false;
        }
        before & (Arrival::Installed as u8 | Arrival::Ended as u8) & !(arrival as u8) != 0
    }

    fn note_crash(&self) {
        self.0.fetch_or(CRASHED, Ordering::SeqCst);
        fence(Ordering::SeqCst);
    }

    /// Its supervisor is about to be freed. No other thread runs.
    pub(super) fn detach(&self) {
        self.0.fetch_or(DETACHED, Ordering::SeqCst);
    }

    /// Whether cleanup has freed its supervisor.
    pub(crate) fn detached(&self) -> bool {
        self.0.load(Ordering::SeqCst) & DETACHED != 0
    }

    fn crashed(&self) -> bool {
        self.0.load(Ordering::SeqCst) & CRASHED != 0
    }
}

impl Seat {
    /// The supervisor whose role this is, live until this incarnation has
    /// finished.
    pub(super) fn supervisor(&self) -> *mut HewSupervisor {
        self.supervisor
    }

    pub(crate) fn occupant(&self) -> Occupant {
        if self.slot.nested {
            Occupant::Supervisor(super::tree::node_id(self.token))
        } else {
            Occupant::Actor(super::tree::actor_id(self.token))
        }
    }

    /// Publish the crash of the actor in this seat and open its record, once.
    /// A second publisher waits until the first has reported it, so the end
    /// that follows never overtakes the crash. The actor has not finished.
    pub(crate) fn crashed(&self) -> FaultRecord {
        if let Some(record) = self.fault.get() {
            return *record;
        }
        // Read before the crash is claimed: an installer that holds the roster
        // may wait for the claim.
        let label = super::lifecycle::role_label(self.supervisor, self.slot);
        let mut orders = None;
        let record = *self.fault.get_or_init(|| {
            let record = crate::exit_status::open_supervised_fault(label);
            orders = Some(self.report_crash(record));
            record
        });
        if let Some(orders) = orders {
            orders.carry_out();
        }
        record
    }

    fn report_crash(&self, record: FaultRecord) -> Orders {
        self.tree.apply(Event::Crashed {
            node: self.node,
            role: self.role,
            occupant: self.occupant(),
            fault: FaultId::new(record.as_raw()),
        })
    }

    /// The incarnation was asked to end by its own handle or its own code.
    pub(crate) fn end_begun(&self, request: Request) {
        self.report_end_begun(request).carry_out();
    }

    fn report_end_begun(&self, request: Request) -> Orders {
        self.tree.apply(Event::EndBegun {
            node: self.node,
            role: self.role,
            occupant: self.occupant(),
            request,
        })
    }

    /// Cut a graceful stop of this incarnation when the role's `stop:` clause
    /// says so.
    pub(crate) fn bound(&self, completion: &NativeActorCompletion, actor: ActorIncarnation) {
        if let Ok(stop_ns @ 1..) = u64::try_from(self.stop_ns) {
            completion.bound_stop(
                actor,
                crate::clock::runtime_now_ns().saturating_add(stop_ns),
            );
        }
    }

    /// Take the ended incarnation out of its role and report its end, in one
    /// step. Its supervisor is live, since it has yet to finish.
    fn ended(&self, completion: &Arc<NativeActorCompletion>, end: TerminalMonitorReason) -> Orders {
        // SAFETY: the supervisor waits for this incarnation to finish.
        let supervisor = unsafe { &*self.supervisor };
        let mut roster = supervisor.roster.lock_or_recover();
        let mut roles = supervisor.book.lock();
        self.ended_locked(&mut roster, &mut roles, completion, end)
    }

    fn ended_locked(
        &self,
        roster: &mut SupervisorRoster,
        roles: &mut Roles,
        completion: &Arc<NativeActorCompletion>,
        end: TerminalMonitorReason,
    ) -> Orders {
        roster.vacate(self.slot, self.token);
        // The supervisor still waits until this end has been published.
        roster.retire(completion);
        if !self.slot.nested && end.end == crate::internal::types::ActorEndReason::Crashed {
            if let Some(spec) = roster
                .child_specs
                .get_mut(self.slot.index as usize)
                .filter(|spec| spec.identity == self.role.0)
            {
                spec.crashes = spec.crashes.saturating_add(1);
            }
        }
        roles.vacate(self.role, self.token, end);
        self.tree.apply(Event::Ended {
            node: self.node,
            role: self.role,
            occupant: self.occupant(),
            fault: self
                .fault
                .get()
                .and_then(|record| FaultId::new(record.as_raw())),
            answer: completion.answer.get().copied().unwrap_or(Answer::Restart),
        })
    }
}

/// The answer a crash hook gave.
pub(crate) fn answer_of(action: i32) -> Answer {
    match action {
        super::CRASH_ACTION_GIVE_UP => Answer::GiveUp,
        super::CRASH_ACTION_ESCALATE => Answer::Escalate,
        _ => Answer::Restart,
    }
}

/// Put the crash of `actor` to its supervisor's tree. False when no supervisor
/// rules on it.
pub(crate) fn publish_crash(actor: &crate::actor::HewActor) -> bool {
    let Some(completion) = actor.native_completion() else {
        return false;
    };
    if completion.arrivals.detached() {
        return false;
    }
    if let Some(seat) = completion.seat.get() {
        seat.crashed();
        return true;
    }
    // Its supervisor may be taking it in: one of the two sees the other. An
    // installer that saw this first leaves the crash to be counted here.
    completion.arrivals.note_crash();
    completion
        .seat
        .get()
        .is_some_and(|seat| seat.crashed().is_some())
}

/// The actor `completion` belongs to has ended and told its observers. Returns
/// what its supervisor's tree leaves to do, for once the end is published.
///
/// # Safety
///
/// The completion has not finished.
pub(crate) unsafe fn actor_ended(
    completion: &Arc<NativeActorCompletion>,
    end: TerminalMonitorReason,
) -> Option<Orders> {
    completion
        .arrivals
        .meets(Arrival::Ended)
        .then(|| {
            completion
                .seat
                .get()
                .map(|seat| seat.ended(completion, end))
        })
        .flatten()
}

/// The nested supervisor `completion` belongs to has ended with everything
/// below it. `installed` is false for one whose construction failed, which
/// its parent never takes in.
pub(crate) fn supervisor_ended(
    completion: &Arc<NativeActorCompletion>,
    installed: bool,
) -> Option<Orders> {
    let seat = completion.seat.get()?;
    (completion.arrivals.meets(Arrival::Ended) || !installed && !completion.arrivals.detached())
        .then(|| seat.ended(completion, TerminalMonitorReason::stopped()))
}

/// Take the incarnation `token` into the role `berth` names, in one step with
/// the report of it that `report` makes. The caller carries out the orders
/// once it has let the child run.
///
/// It is reported even when the tree has no place for it any more; the tree
/// then ends it. One that has already ended is reported with its end.
pub(super) fn install(
    sup: &HewSupervisor,
    roster: &mut SupervisorRoster,
    berth: Berth,
    token: HewLocalPidId,
    report: impl FnOnce(Occupant) -> Orders,
) -> Orders {
    use crate::lifetime::{live_actors, local_handles};
    let slot = berth.slot;
    let index = slot.index as usize;
    let (completion, actor) = if slot.nested {
        (
            local_handles::current_supervisor_completion(token)
                .expect("a constructed supervisor keeps its completion"),
            ActorIncarnation::NONE,
        )
    } else {
        live_actors::token_completion(token).expect("a constructed actor keeps its completion")
    };
    let pin = (!slot.nested)
        .then(|| live_actors::pin_actor(token))
        .flatten();
    if let Some(pin) = &pin {
        let raw = pin.as_ptr();
        // SAFETY: the pin keeps the actor live, and its construction, which
        // hands it over here, is the only writer of these fields.
        unsafe {
            (*raw).supervisor = berth.supervisor.cast();
            (*raw).supervisor_child_index = i32::try_from(slot.index).unwrap_or(-1);
            if let Some(mailbox) = (*raw).mailbox.cast::<crate::mailbox::HewMailbox>().as_ref() {
                mailbox.attach_supervisor(super::Membership {
                    tree: Arc::clone(&berth.tree),
                    node: berth.node,
                });
            }
        }
    }
    let seat = completion.seat.get_or_init(|| Box::new(berth.seat(token)));
    // Pairs with a crash or a request that looks for the seat after it has
    // recorded itself.
    fence(Ordering::SeqCst);
    let crashed_first = !slot.nested && completion.arrivals.crashed();
    // From here an end waits for the roster lock.
    let ended_first = completion.arrivals.meets(Arrival::Installed);
    let mut roles = sup.book.lock();
    let mut orders = report(seat.occupant());
    let held = sup
        .book
        .tree
        .read(|forest| forest.holds(seat.node, seat.role, seat.occupant()));
    if held {
        let target = crate::actor_native::NativeWaitTarget {
            completion: Arc::clone(&completion),
            actor,
        };
        let occupant = if slot.nested {
            local_handles::current_supervisor_control(token).map(|control| {
                super::Occupant::Nested {
                    token,
                    book: Arc::clone(control.book()),
                    target: Some(target),
                }
            })
        } else {
            Some(super::Occupant::Actor {
                actor,
                target: Some(target),
            })
        };
        if let Some(state) = roles.get_mut(slot) {
            if let Some(occupant) = occupant {
                state.install(occupant);
            }
        }
        if slot.nested {
            roster.nested[index].token = token;
        } else if !ended_first {
            roster.children[index] = pin
                .as_ref()
                .map_or(std::ptr::null_mut(), live_actors::ActorPin::as_ptr);
        }
        if let Some(set) = (!slot.nested)
            .then(|| roster.child_specs[index].member)
            .flatten()
        {
            roles.publish_member(index, set);
        }
    } else {
        roster.retire(&completion);
    }
    if crashed_first && seat.fault.set(FaultRecord::NONE).is_ok() {
        // Counted by the thread that found no seat; the role still crashed.
        orders.append(seat.report_crash(FaultRecord::NONE));
    }
    if ended_first {
        let end = completion
            .end()
            .unwrap_or_else(TerminalMonitorReason::stopped);
        orders.append(seat.ended_locked(roster, &mut roles, &completion, end));
    } else if !slot.nested {
        use crate::actor_native::EndCause;
        if let Some(cause) = completion.cause().filter(|cause| *cause != EndCause::Crash) {
            orders.append(seat.report_end_begun(cause.request()));
            // Asked before it had a seat, by its own code or by the tree: only
            // the seat says whether and when a stop cuts it.
            orders.end_actor(seat, cause.request());
        }
    }
    orders
}
