//! The role an actor or nested supervisor fills, kept with its completion so
//! its end reaches the role from whichever thread finishes it.

use std::sync::atomic::{AtomicU8, Ordering};
use std::sync::{Arc, OnceLock};

use super::tree::{Orders, Tree};
use super::{HewSupervisor, RoleBook, Slot};
use crate::exit_status::{FaultRecord, RoleLabel};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::TerminalMonitorReason;
use crate::supervision::{Answer, Event, FaultId, NodeId, Occupant, Request, RoleIx};
use crate::util::MutexExt as _;

/// One incarnation's place in its supervisor. Set once, by the thread that
/// installs it.
#[derive(Debug)]
pub(crate) struct Seat {
    pub(crate) book: Arc<RoleBook>,
    pub(crate) role: RoleIx,
    pub(crate) slot: Slot,
    pub(crate) token: HewLocalPidId,
    /// The role's declared `stop:` bound in nanoseconds; negative for none.
    pub(crate) stop_ns: i64,
    /// The supervisor whose role this is. It waits for the completion that
    /// holds this seat before it is freed.
    supervisor: *mut HewSupervisor,
    fault: OnceLock<FaultRecord>,
}

// SAFETY: the pointer is read only while the seat's incarnation has yet to
// finish, which its supervisor waits for; the rest is shared data.
unsafe impl Send for Seat {}
// SAFETY: as above.
unsafe impl Sync for Seat {}

/// Which of an incarnation's two reports have been made. The end is reported
/// once both have, by whichever comes second: a child can end before its
/// supervisor takes it in.
#[derive(Debug, Default)]
pub(crate) struct Arrivals(AtomicU8);

#[derive(Clone, Copy, Debug)]
#[repr(u8)]
pub(crate) enum Arrival {
    Installed = 1,
    Ended = 2,
}

impl Arrivals {
    /// Record `arrival`; true when the other one came first.
    pub(crate) fn meets(&self, arrival: Arrival) -> bool {
        let before = self.0.fetch_or(arrival as u8, Ordering::SeqCst);
        before & !(arrival as u8) != 0
    }
}

impl Seat {
    /// # Safety
    ///
    /// `supervisor` is live, and stays so until the completion this seat is
    /// set on has finished.
    pub(super) unsafe fn new(
        supervisor: *mut HewSupervisor,
        role: RoleIx,
        slot: Slot,
        token: HewLocalPidId,
        stop_ns: i64,
    ) -> Self {
        Self {
            // SAFETY: forwarded from this function's contract.
            book: Arc::clone(unsafe { &(*supervisor).book }),
            role,
            slot,
            token,
            stop_ns,
            supervisor,
            fault: OnceLock::new(),
        }
    }

    pub(crate) fn tree(&self) -> &Arc<Tree> {
        &self.book.tree
    }

    pub(crate) fn node(&self) -> NodeId {
        self.book.node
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
    /// that follows never overtakes the crash.
    ///
    /// # Safety
    ///
    /// The actor has not finished.
    pub(crate) unsafe fn crashed(&self, in_stop_hook: bool) -> FaultRecord {
        let mut orders = None;
        let record = *self.fault.get_or_init(|| {
            let label = RoleLabel {
                path: super::role_path(self.supervisor, self.slot.index),
                background: super::child_is_background(self.supervisor, self.slot.index),
            };
            let record = crate::exit_status::open_supervised_fault(label);
            orders = Some(self.tree().apply(Event::Crashed {
                node: self.node(),
                role: self.role,
                occupant: self.occupant(),
                fault: FaultId::new(record.as_raw()),
                in_stop_hook,
            }));
            record
        });
        if let Some(orders) = orders {
            orders.carry_out();
        }
        record
    }

    /// The incarnation was asked to end by its own handle or its own code.
    pub(crate) fn end_begun(&self, request: Request) {
        self.tree().report(Event::EndBegun {
            node: self.node(),
            role: self.role,
            occupant: self.occupant(),
            request,
        });
    }

    /// Take the ended incarnation out of its role and report its end, in one
    /// step. The caller carries out the orders once the end is published.
    ///
    /// # Safety
    ///
    /// The supervisor is live: the incarnation has yet to finish, or the
    /// caller is the supervisor's own construction.
    pub(super) unsafe fn ended(&self, end: TerminalMonitorReason, answer: Answer) -> Orders {
        // SAFETY: forwarded from this function's contract.
        let supervisor = unsafe { &*self.supervisor };
        let mut roster = supervisor.roster.lock_or_recover();
        let index = self.slot.index as usize;
        roster.vacate(self.slot, self.role, self.token);
        if !self.slot.nested && end.end == crate::internal::types::ActorEndReason::Crashed {
            if let Some(spec) = roster
                .child_specs
                .get_mut(index)
                .filter(|spec| spec.identity == self.role.0)
            {
                spec.crashes = spec.crashes.saturating_add(1);
            }
        }
        let mut roles = self.book.lock();
        if let Some(state) = roles.role_mut(self.role) {
            state.vacate(self.occupant(), end);
        }
        self.tree().apply(Event::Ended {
            node: self.node(),
            role: self.role,
            occupant: self.occupant(),
            fault: self
                .fault
                .get()
                .and_then(|record| FaultId::new(record.as_raw())),
            answer,
        })
    }
}

/// The answer a crash hook gave, or an ordinary restart without one.
pub(super) fn answer_of(action: Option<i32>) -> Answer {
    match action {
        Some(super::CRASH_ACTION_GIVE_UP) => Answer::GiveUp,
        Some(super::CRASH_ACTION_ESCALATE) => Answer::Escalate,
        _ => Answer::Restart,
    }
}

/// The actor `completion` belongs to has ended and told its observers. Returns
/// what its supervisor's tree leaves to do, for once the end is published.
///
/// # Safety
///
/// The completion has not finished.
pub(crate) unsafe fn actor_ended(
    actor: &crate::actor::HewActor,
    completion: &crate::actor_native::NativeActorCompletion,
    end: TerminalMonitorReason,
) -> Option<Orders> {
    if !completion.arrivals.meets(Arrival::Ended) {
        return None;
    }
    let answer = answer_of(
        actor
            .native
            .as_ref()
            .and_then(crate::actor_native::NativeActor::crash_action),
    );
    // SAFETY: forwarded from this function's contract.
    completion
        .seat
        .get()
        .map(|seat| unsafe { seat.ended(end, answer) })
}

/// The book's record of the incarnation in `actor`.
pub(super) fn actor_occupant(
    actor: ActorIncarnation,
    completion: &Arc<crate::actor_native::NativeActorCompletion>,
) -> super::Occupant {
    super::Occupant::Actor {
        actor,
        target: Some(crate::actor_native::NativeWaitTarget {
            completion: Arc::clone(completion),
            actor,
        }),
    }
}
