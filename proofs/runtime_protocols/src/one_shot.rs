//! Theorems over the production one-shot protocol and consuming delivery token.
use super::*;
use std::cell::{Cell, RefCell};

fn arbitrary_phase() -> Phase {
    match kani::any::<u8>() % 6 {
        0 => Phase::Scheduled,
        1 => Phase::Fired,
        2 => Phase::Disarmed,
        3 => Phase::Started,
        4 => Phase::Cancelled,
        _ => Phase::Overdue,
    }
}

fn arbitrary_deadline() -> Deadline {
    let fraction_ns: u32 = kani::any();
    kani::assume(fraction_ns < 1_000_000);
    Deadline {
        millis: kani::any(),
        fraction_ns,
    }
}

/// What an operation answers its caller.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Answer {
    Nothing,
    /// A firing that delivers, or a cancellation that returns, the payload.
    Payload(u64),
    /// A firing of the overdue deadline.
    Deadline,
    Start {
        allowed: bool,
        fault: bool,
    },
    /// A loss that settled the delivery, and whether it faults its owner.
    Lost(bool),
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Operation {
    Fire,
    Cancel,
    Start,
    Lose { obligated: bool, discarded: bool },
    // Only firing has authority to arm the overdue obligation.
    ArmOverdue,
}

fn arbitrary_operation() -> Operation {
    match kani::any::<u8>() % 5 {
        0 => Operation::Fire,
        1 => Operation::Cancel,
        2 => Operation::Start,
        3 => Operation::Lose {
            obligated: kani::any(),
            discarded: kani::any(),
        },
        _ => Operation::ArmOverdue,
    }
}

/// The protocol: the phase an operation leaves and what it answers.
fn transition(phase: Phase, operation: Operation, identity: u64, expired: bool) -> (Phase, Answer) {
    match (phase, operation) {
        (Phase::Scheduled, Operation::Fire) => (Phase::Fired, Answer::Payload(identity)),
        (Phase::Fired, Operation::Fire) => (Phase::Fired, Answer::Deadline),
        (Phase::Scheduled, Operation::Cancel) => (Phase::Cancelled, Answer::Payload(identity)),
        // A delivery outlives its late cancellation, without its deadline.
        (Phase::Fired, Operation::Cancel) => (Phase::Disarmed, Answer::Nothing),
        (Phase::Fired, Operation::Start) if expired => (
            Phase::Overdue,
            Answer::Start {
                allowed: false,
                fault: true,
            },
        ),
        (Phase::Fired | Phase::Disarmed, Operation::Start) => (
            Phase::Started,
            Answer::Start {
                allowed: true,
                fault: false,
            },
        ),
        (_, Operation::Start) => (
            phase,
            Answer::Start {
                allowed: false,
                fault: false,
            },
        ),
        (Phase::Fired, Operation::Lose { obligated, .. }) => (
            if obligated {
                Phase::Overdue
            } else {
                Phase::Cancelled
            },
            Answer::Lost(obligated),
        ),
        // A deadline collected before a late cancellation loses to it.
        (
            Phase::Disarmed,
            Operation::Lose {
                discarded: true, ..
            },
        ) => (Phase::Cancelled, Answer::Nothing),
        _ => (phase, Answer::Nothing),
    }
}

#[kani::proof]
fn one_shot_inductive_custody_and_terminal_sealing() {
    // Every state satisfying the custody invariant, not a bounded sample of
    // histories. The postcondition is the same invariant for induction.
    let phase = arbitrary_phase();
    let identity: u64 = kani::any();
    let mut request = Request {
        phase,
        envelope: (phase == Phase::Scheduled).then_some(identity),
        deadline: kani::any::<bool>().then(arbitrary_deadline),
    };
    let now = arbitrary_deadline();
    let expired = request.deadline.is_some_and(|limit| now >= limit);
    let operation = arbitrary_operation();
    let answer = match operation {
        Operation::Fire => match request.fire() {
            Firing::Deliver(value) => Answer::Payload(value),
            Firing::Deadline => Answer::Deadline,
            Firing::Ignore => Answer::Nothing,
        },
        Operation::Cancel => request.cancel().map_or(Answer::Nothing, Answer::Payload),
        Operation::Start => {
            let Start { allowed, fault } = request.start(now);
            Answer::Start { allowed, fault }
        }
        Operation::Lose {
            obligated,
            discarded,
        } => request
            .lost(obligated, discarded)
            .map_or(Answer::Nothing, Answer::Lost),
        Operation::ArmOverdue => {
            if phase == Phase::Fired {
                let limit = arbitrary_deadline();
                request.arm_overdue(limit);
                assert_eq!(
                    request.deadline,
                    Some(limit),
                    "one-shot: an armed deadline changed"
                );
            }
            Answer::Nothing
        }
    };
    let expected = transition(phase, operation, identity, expired);
    assert_eq!(
        request.phase, expected.0,
        "one-shot: an operation left another phase"
    );
    assert_eq!(
        answer, expected.1,
        "one-shot: an operation answered something else"
    );
    assert_eq!(
        request.envelope,
        (request.phase == Phase::Scheduled).then_some(identity),
        "one-shot: custody and phase must remain consistent after every transition"
    );
    // Settled is settled: no operation reopens it, and nothing starts again.
    let settled = [Phase::Started, Phase::Cancelled, Phase::Overdue];
    if settled.contains(&request.phase) {
        let sealed = request.phase;
        let start = request.start(arbitrary_deadline());
        assert!(
            request.phase == sealed && !start.allowed && !start.fault,
            "one-shot: a settled delivery started again"
        );
    }
    kani::cover!(
        matches!(answer, Answer::Payload(_)) && operation == Operation::Fire,
        "firing transfers payload"
    );
    kani::cover!(
        matches!(answer, Answer::Payload(_)) && operation == Operation::Cancel,
        "cancellation returns payload for cleanup"
    );
    kani::cover!(
        phase == Phase::Disarmed && request.phase == Phase::Started,
        "post-fire cancellation preserves one delivery"
    );
    kani::cover!(
        phase == Phase::Disarmed
            && matches!(
                operation,
                Operation::Lose {
                    discarded: false,
                    ..
                }
            ),
        "a collected deadline loses to a late cancellation"
    );
    kani::cover!(
        answer == Answer::Lost(true),
        "a lost obligated delivery faults"
    );
    kani::cover!(
        answer == Answer::Lost(false),
        "a lost delivery without an obligation settles"
    );
}

struct Owner {
    request: RefCell<Request<u64>>,
    starts: Cell<u8>,
    faults: Cell<u8>,
    obligated: bool,
    now: Deadline,
}
impl Owner {
    fn lose(&self, discarded: bool) {
        let fault = self.request.borrow_mut().lost(self.obligated, discarded);
        let fault = u8::from(fault.unwrap_or(false));
        self.faults.set(self.faults.get() + fault);
    }
    fn cancel_late(&self) -> bool {
        let cancels = kani::any();
        if cancels {
            assert_eq!(
                self.request.borrow_mut().cancel(),
                None,
                "one-shot: a late cancellation returned a delivered payload"
            );
        }
        cancels
    }
}
impl DeliveryOwner for &Owner {
    fn start(&self) -> bool {
        let claim = self.request.borrow_mut().start(self.now);
        self.starts.set(self.starts.get() + u8::from(claim.allowed));
        self.faults.set(self.faults.get() + u8::from(claim.fault));
        claim.allowed
    }
    fn discarded(&self) {
        self.lose(true);
    }
}

#[kani::proof]
#[kani::unwind(2)]
fn one_shot_firing_cancel_and_consuming_delivery_compose() {
    let identity: u64 = kani::any();
    let limit = arbitrary_deadline();
    let owner = Owner {
        request: RefCell::new(Request::new(identity)),
        starts: Cell::new(0),
        faults: Cell::new(0),
        obligated: kani::any(),
        now: arbitrary_deadline(),
    };
    let cancel_before_fire: bool = kani::any();
    let discard: bool = kani::any();
    let deadline_fires: bool = kani::any();
    let mut retired = 0;
    if cancel_before_fire {
        assert_eq!(owner.request.borrow_mut().cancel(), Some(identity));
        retired += 1;
    }
    // Whether a late cancellation disarmed the delivery, and whether its
    // deadline settled it first.
    let mut disarmed = false;
    let mut overdue = false;
    // The list collector's callback/removal exclusion has its own theorem.
    // Here fire is permitted even after cancellation, as with a callback
    // already collected outside the wheel lock. No queue semantics are assumed.
    let firing = owner.request.borrow_mut().fire();
    if let Firing::Deliver(received) = firing {
        assert!(!cancel_before_fire);
        assert_eq!(received, identity);
        if owner.obligated {
            owner.request.borrow_mut().arm_overdue(limit);
        }
        let delivery = Delivery::new(&owner);
        disarmed |= owner.cancel_late();
        if owner.obligated && deadline_fires {
            // The callback releases the request between its two steps, so a
            // cancellation can land there.
            let deadline = matches!(owner.request.borrow_mut().fire(), Firing::Deadline);
            assert_eq!(
                deadline, !disarmed,
                "one-shot: a disarmed deadline fired, or an armed one did not"
            );
            disarmed |= owner.cancel_late();
            if deadline {
                owner.lose(false);
                overdue = !disarmed;
            }
        }
        disarmed |= owner.cancel_late() && !overdue;
        if discard {
            drop(delivery);
        } else {
            delivery.start();
        }
        retired += 1;
    }
    let expired = owner.obligated && owner.now >= limit;
    assert_eq!(retired, 1, "one-shot: exactly one payload retirement path");
    assert_eq!(
        owner.starts.get(),
        u8::from(!cancel_before_fire && !discard && !overdue && (disarmed || !expired)),
        "one-shot: exactly the consumed dispatch token may start"
    );
    assert_eq!(
        owner.faults.get(),
        u8::from(
            !cancel_before_fire
                && (overdue || (owner.obligated && !disarmed && (discard || expired)))
        ),
        "one-shot: losing an obligated delivery must fault exactly once"
    );
    assert!(owner.request.borrow().envelope.is_none());
    assert!(
        !owner.request.borrow_mut().start(owner.now).allowed,
        "one-shot: settlement must seal all subsequent starts"
    );
    kani::cover!(
        cancel_before_fire,
        "collected callback cannot redeliver cancelled custody"
    );
    kani::cover!(
        !cancel_before_fire && discard && !disarmed && !overdue && owner.obligated,
        "dropping obligated delivery faults once"
    );
    kani::cover!(
        !cancel_before_fire && discard && !owner.obligated,
        "dropping a delivery without an obligation settles it"
    );
    kani::cover!(
        !cancel_before_fire && !discard && disarmed && deadline_fires && owner.obligated,
        "disarmed delivery can start once, although its deadline was collected"
    );
    kani::cover!(overdue, "a deadline settles its delivery first");
}
