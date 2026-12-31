//! What supervision decides: which supervisor answers a crash, what a restart
//! takes and in what order, when a stop waits, and how each crash settles
//! (spec 5.2 to 5.5, 5.8 and 5.10).
//!
//! [`Forest`] holds every fact behind those answers for one runtime, and
//! [`Forest::apply`] is the only function that changes them. It returns
//! [`Command`]s: what the runtime then does outside the lock, and reports back
//! as further events. A report that no longer matches the state it was
//! requested in changes nothing.
//!
//! Three facts are worked out when asked and never stored, because each spans
//! several supervisors: whether a crash below a supervisor still waits for a
//! restart, how a role reads to an observer, and who answers a late crash.

mod recovery;
mod view;

// Deciding uses no unsafe code and no thread, so a sanitizer finds nothing in
// it that the ordinary run does not.
#[cfg(all(test, not(hew_sanitized)))]
mod explore;

use std::collections::{BTreeMap, BTreeSet};
use std::num::NonZeroU64;

pub(crate) use recovery::{Phase, Recovery, RecoveryId};
pub(crate) use view::Ruling;

/// One supervisor incarnation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct NodeId(pub(crate) u64);

/// A role of one supervisor, never given to another role.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct RoleIx(pub(crate) u64);

/// One armed delay.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct ArmingId(pub(crate) u64);

/// The record of one supervised crash. A crash whose record could not be
/// reserved has none, and the process already counts it as unrecovered.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct FaultId(pub(crate) NonZeroU64);

impl FaultId {
    /// The record numbered `raw`, or `None` for a crash that has none.
    pub(crate) fn new(raw: u64) -> Option<Self> {
        NonZeroU64::new(raw).map(Self)
    }
}

/// What holds a role.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum Occupant {
    Actor(u64),
    Supervisor(NodeId),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum Request {
    Stop,
    Terminate,
}

/// What an `#[on(crash)]` hook answered; a child without one answers
/// `Restart`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Answer {
    Restart,
    GiveUp,
    Escalate,
}

/// How a crash settles.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) enum Outcome {
    Recovered,
    /// The program declared that the child stays down.
    Accepted,
    Unrecovered,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Strategy {
    OneForOne,
    OneForAll,
    RestForOne,
}

/// The ends a role comes back from.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Returns {
    pub(crate) stopped: bool,
    pub(crate) terminated: bool,
    pub(crate) crashed: bool,
}

impl Returns {
    fn after(self, request: Request) -> bool {
        match request {
            Request::Stop => self.stopped,
            Request::Terminate => self.terminated,
        }
    }
}

/// A role as its supervisor declares it.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Declared {
    pub(crate) returns: Returns,
    /// The declaration the role belongs to; every member of a set shares one.
    pub(crate) declaration: u32,
    pub(crate) set: bool,
    /// The role's place in start order.
    pub(crate) start: u32,
    pub(crate) backoff: Option<Backoff>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Backoff {
    pub(crate) initial: u64,
    pub(crate) maximum: u64,
    delay: u64,
    installed: Option<u64>,
}

impl Backoff {
    pub(crate) fn new(initial: u64, maximum: u64) -> Self {
        Self {
            initial,
            maximum,
            delay: 0,
            installed: None,
        }
    }

    /// The delay before the next restart: it doubles until a replacement has
    /// run without failure for the restart window.
    fn next(&mut self, now: u64, window: u64) -> u64 {
        let healthy = self
            .installed
            .take()
            .is_some_and(|since| now.saturating_sub(since) >= window);
        self.delay = if self.delay == 0 || healthy {
            self.initial.min(self.maximum)
        } else {
            self.delay.saturating_mul(2).min(self.maximum)
        };
        self.delay
    }
}

/// How the occupant of a role stands.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum State {
    Up,
    /// Its crash is known; its end has yet to be reported.
    Crashing,
    /// Asked to end by a request to the role.
    Requested(Request),
    /// Stopped by a restart that takes the role.
    Taken,
    /// A supervisor that gave up; its parent has already ruled on it.
    GaveUp,
    /// No occupant, and none declined.
    Vacant,
    /// Down for good.
    Gone,
}

/// A request a role holds for the incarnation that returns.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct Held {
    /// What decides whether the role returns: a stop, once one was asked for.
    rules: Request,
    /// How the incarnation ends: a terminate escalates a stop.
    ends: Request,
}

impl Held {
    fn new(request: Request) -> Self {
        Self {
            rules: request,
            ends: request,
        }
    }

    fn with(self, earlier: Option<Self>) -> Self {
        earlier.map_or(self, |earlier| Self {
            rules: self.rules.min(earlier.rules),
            ends: self.ends.max(earlier.ends),
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Role {
    declared: Declared,
    occupant: Option<Occupant>,
    state: State,
    /// A request waiting for the incarnation that returns.
    held: Option<Held>,
    /// Requests for roles below this one, by their path from here, waiting for
    /// the supervisor that returns.
    passed: BTreeMap<Vec<RoleIx>, Held>,
    /// When it began to fail, which is when its restart counts.
    failed_at: Option<u64>,
}

impl Role {
    fn vacant(declared: Declared) -> Self {
        Self {
            declared,
            occupant: None,
            state: State::Vacant,
            held: None,
            passed: BTreeMap::new(),
            failed_at: None,
        }
    }
}

/// Why a supervisor ends.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum End {
    Asked(Request),
    GaveUp,
}

/// Who answers for the crashes below a supervisor that can no longer rule.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Heir {
    Recovery(RecoveryId),
    Settled(Outcome),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Node {
    /// The role this supervisor was made for. Known before its construction
    /// starts and never changed; a supervisor without one is a root.
    parent: Option<(NodeId, RoleIx)>,
    strategy: Strategy,
    intensity: u64,
    window: u64,
    restarts: Vec<u64>,
    /// The first role its budget could not restart, and the restarts it had
    /// made. It gives up once no construction is under way.
    refused: Option<(RoleIx, u64)>,
    /// Its children are still being started for the first time.
    starting: bool,
    end: Option<End>,
    heir: Option<Heir>,
    /// A stop waiting for the crashes below to be answered.
    held: bool,
    roles: BTreeMap<RoleIx, Role>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Fault {
    node: NodeId,
    role: RoleIx,
    /// The incarnation that crashed; none for one that never finished `init`.
    occupant: Option<Occupant>,
    /// The restart answering it; none until its supervisor rules.
    owner: Option<RecoveryId>,
}

pub(crate) enum Event {
    /// A supervisor exists and is about to start its children.
    Created {
        node: NodeId,
        parent: Option<(NodeId, RoleIx)>,
        strategy: Strategy,
        intensity: u64,
        window: u64,
    },
    Declared {
        node: NodeId,
        role: RoleIx,
        declared: Declared,
    },
    /// A child's first incarnation, outside any restart.
    Installed {
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
    },
    /// Every child of `node` started once.
    Started {
        node: NodeId,
    },
    /// A supervised actor crashed. Published before its caller is answered. A
    /// fault in a stop hook is not one: it counts on its own (spec 5.10.3 rule 4).
    Crashed {
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
        fault: Option<FaultId>,
    },
    /// An occupant has ended and released everything it held. Reported after
    /// the occupant itself was, also when it ended first.
    Ended {
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
        fault: Option<FaultId>,
        answer: Answer,
    },
    /// The construction asked for by [`Command::Build`] finished.
    Built {
        recovery: RecoveryId,
        node: NodeId,
        role: RoleIx,
        built: Built,
    },
    DelayElapsed {
        node: NodeId,
        arming: ArmingId,
    },
    /// The role that `path` reaches from `node`, by the nested roles on the
    /// way, is asked to end.
    RequestRole {
        node: NodeId,
        path: Vec<RoleIx>,
        request: Request,
    },
    /// The occupant of a role was asked to end by its own handle or its own
    /// code, which ends it already.
    EndBegun {
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
        request: Request,
    },
    RequestNode {
        node: NodeId,
        request: Request,
    },
    /// A top-level supervisor's teardown has begun, whatever it waited for.
    Ending {
        node: NodeId,
    },
    /// A shutdown request or a termination signal arrived.
    ProgramEnd,
    /// No restart may run from here on.
    Cut,
    /// The cut found nothing to end: the program runs on, and so do restarts.
    CutNothing,
    /// A supervisor that holds no role has ended with everything below it.
    Released {
        node: NodeId,
    },
}

/// What a restart's construction made.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Built {
    Up(Occupant),
    /// The replacement faulted in its `init`, which is a crash of its role
    /// (spec 5.5).
    Faulted(Option<FaultId>),
    /// It was cancelled, or its declaration is gone.
    Nothing,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Command {
    /// End an actor. A later command for the same actor raises the request.
    EndActor {
        node: NodeId,
        role: RoleIx,
        actor: u64,
        request: Request,
    },
    /// End a supervisor and its children. A later one raises the request.
    EndNode {
        node: NodeId,
        request: Request,
        /// It gave up, which observers of the supervisor hear as a crash.
        failed: bool,
    },
    Build {
        recovery: RecoveryId,
        node: NodeId,
        role: RoleIx,
    },
    CancelBuild {
        recovery: RecoveryId,
        node: NodeId,
        role: RoleIx,
    },
    /// End a replacement nothing waits for any more.
    DiscardActor {
        actor: u64,
    },
    Arm {
        node: NodeId,
        arming: ArmingId,
        delay: u64,
    },
    Disarm {
        arming: ArmingId,
    },
    Settle {
        fault: FaultId,
        outcome: Outcome,
    },
    /// `role` will not hold an incarnation again.
    Spent {
        node: NodeId,
        role: RoleIx,
    },
    /// A restart for `role` was charged. This one and the next two are for
    /// traces and reports.
    Restarting {
        node: NodeId,
        role: RoleIx,
    },
    /// The failure of `role` is one more than the restarts allowed.
    Exhausted {
        node: NodeId,
        role: RoleIx,
        restarts: u64,
    },
    /// The nested supervisor `node` gave up. `answered` unless its parent leaves
    /// it down: its role stays down, was asked to, or the parent is ending.
    Escalated {
        node: NodeId,
        answered: bool,
    },
    /// A top-level supervisor failed, which fails the program (spec 5.9.2).
    FailProgram,
}

/// The answer to a set member that a program starts.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Admission {
    Joined,
    /// A restart is under way, and the member joins what it leaves.
    Wait,
    /// The supervisor is stopping, or was asked to.
    Refused,
}

/// The supervisors of one tree.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub(crate) struct Forest {
    nodes: BTreeMap<NodeId, Node>,
    faults: BTreeMap<FaultId, Fault>,
    recoveries: BTreeMap<RecoveryId, Recovery>,
    next: u64,
    cut: bool,
    commands: Vec<Command>,
}

impl Forest {
    /// Apply one event at time `now`, and return what it leaves to do.
    #[must_use]
    pub(crate) fn apply(&mut self, event: Event, now: u64) -> Vec<Command> {
        match event {
            Event::Created {
                node,
                parent,
                strategy,
                intensity,
                window,
            } => {
                self.nodes.insert(
                    node,
                    Node {
                        parent,
                        strategy,
                        intensity,
                        window,
                        restarts: Vec::new(),
                        refused: None,
                        starting: true,
                        end: None,
                        heir: None,
                        held: false,
                        roles: BTreeMap::new(),
                    },
                );
            }
            Event::Declared {
                node,
                role,
                declared,
            } => {
                if let Some(node) = self.nodes.get_mut(&node) {
                    node.roles.insert(role, Role::vacant(declared));
                }
            }
            Event::Installed {
                node,
                role,
                occupant,
            } => self.install(node, role, occupant, now),
            Event::Started { node } => {
                if let Some(state) = self.nodes.get_mut(&node) {
                    state.starting = false;
                    self.resume_waiting(node, now);
                }
            }
            Event::Crashed {
                node,
                role,
                occupant,
                fault,
            } => self.crashed(node, role, occupant, fault, now),
            Event::Ended {
                node,
                role,
                occupant,
                fault,
                answer,
            } => self.ended(node, role, occupant, fault, answer, now),
            Event::Built {
                recovery,
                node,
                role,
                built,
            } => self.built(recovery, (node, role), built, now),
            Event::DelayElapsed { node, arming } => self.delay_elapsed(node, arming, now),
            Event::RequestRole {
                node,
                path,
                request,
            } => self.request_path(node, &path, Held::new(request), now),
            Event::EndBegun {
                node,
                role,
                occupant,
                request,
            } => {
                if let Some(slot) = self.role_mut(node, role) {
                    if slot.occupant == Some(occupant) && slot.state == State::Up {
                        slot.state = State::Requested(request);
                        slot.failed_at = Some(now);
                    }
                }
            }
            Event::RequestNode { node, request } => self.request_node(node, request, now),
            Event::Ending { node } => self.begin_end(node, End::Asked(Request::Stop)),
            Event::ProgramEnd => self.program_end(now),
            Event::Cut => {
                self.cut = true;
                let all: Vec<_> = self.recoveries.keys().copied().collect();
                for recovery in all {
                    self.abandon(recovery);
                }
            }
            Event::CutNothing => self.cut = false,
            Event::Released { node } => self.forget(node),
        }
        self.apply_held(now);
        self.drop_spent_requests();
        std::mem::take(&mut self.commands)
    }

    /// Take in a set member whose `init` returned, as the occupant of a new
    /// `role`. The answer and the member's place are one step, so no stop
    /// comes between them.
    pub(crate) fn admit(
        &mut self,
        node: NodeId,
        role: RoleIx,
        declared: Declared,
        actor: u64,
        now: u64,
    ) -> Admission {
        if self.refuses_starts(node) {
            return Admission::Refused;
        }
        let restarting = self.recoveries.values().any(|recovery| {
            recovery.node == node && !matches!(recovery.phase, Phase::Delayed { .. })
        });
        let Some(state) = self.nodes.get_mut(&node) else {
            return Admission::Refused;
        };
        if state.starting || restarting {
            return Admission::Wait;
        }
        state.roles.insert(role, Role::vacant(declared));
        self.install(node, role, Occupant::Actor(actor), now);
        Admission::Joined
    }

    /// Whether `node` takes in no more members: it, or a supervisor above it,
    /// ends or was asked to (spec 5.1). A stop held behind a restart counts,
    /// because that restart may wait on the start.
    pub(crate) fn refuses_starts(&self, node: NodeId) -> bool {
        self.upward(node).any(|at| {
            self.nodes.get(&at).is_none_or(|state| {
                state.end.is_some()
                    || state.held
                    || state.parent.is_some_and(|(parent, role)| {
                        self.role(parent, role)
                            .is_some_and(|slot| slot.held.is_some())
                    })
            })
        })
    }

    fn role(&self, node: NodeId, role: RoleIx) -> Option<&Role> {
        self.nodes.get(&node)?.roles.get(&role)
    }

    fn role_mut(&mut self, node: NodeId, role: RoleIx) -> Option<&mut Role> {
        self.nodes.get_mut(&node)?.roles.get_mut(&role)
    }

    /// `node` and each supervisor above it.
    fn upward(&self, node: NodeId) -> impl Iterator<Item = NodeId> + '_ {
        std::iter::successors(Some(node), |at| Some(self.nodes.get(at)?.parent?.0))
    }

    pub(crate) fn is_below(&self, node: NodeId, above: NodeId) -> bool {
        self.upward(node).any(|at| at == above)
    }

    /// Whether `node` or a supervisor above it has begun to end.
    pub(crate) fn is_ending(&self, node: NodeId) -> bool {
        self.upward(node)
            .any(|at| self.nodes.get(&at).is_none_or(|node| node.end.is_some()))
    }

    fn fresh(&mut self) -> u64 {
        self.next += 1;
        self.next
    }

    fn install(&mut self, node: NodeId, role: RoleIx, occupant: Occupant, now: u64) {
        let ending = self.is_ending(node);
        // A child runs before its supervisor hears of it, so it can have
        // crashed already.
        let crashed = self
            .faults
            .values()
            .any(|fault| fault.occupant == Some(occupant));
        let Some(state) = self.role_mut(node, role) else {
            self.discard(occupant);
            return;
        };
        if ending || state.state != State::Vacant || state.occupant.is_some() {
            self.discard(occupant);
            return;
        }
        state.occupant = Some(occupant);
        state.state = if crashed { State::Crashing } else { State::Up };
        state.failed_at = crashed.then_some(now);
        if let Some(backoff) = &mut state.declared.backoff {
            backoff.installed = Some(now);
        }
        // A supervisor can give up before its role holds it. Its parent ruled
        // on it then, and the role now shows it leaving.
        if let Occupant::Supervisor(child) = occupant {
            if self.nodes.get(&child).is_some_and(|c| c.end.is_some()) {
                self.show_given_up(node, role);
            }
        }
    }

    /// Mark the supervisor in `role` as having given up. A `temporary` role is
    /// down for good from there.
    fn show_given_up(&mut self, node: NodeId, role: RoleIx) {
        if let Some(slot) = self.role_mut(node, role) {
            slot.state = if slot.declared.returns == Returns::NEVER {
                State::Requested(Request::Stop)
            } else {
                State::GaveUp
            };
        }
    }

    /// End a replacement no role waits for.
    fn discard(&mut self, occupant: Occupant) {
        match occupant {
            Occupant::Actor(actor) => self.commands.push(Command::DiscardActor { actor }),
            Occupant::Supervisor(node) => self.begin_end(node, End::Asked(Request::Terminate)),
        }
    }

    fn crashed(
        &mut self,
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
        fault: Option<FaultId>,
        now: u64,
    ) {
        if let Some(fault) = fault {
            self.faults.insert(
                fault,
                Fault {
                    node,
                    role,
                    occupant: Some(occupant),
                    owner: None,
                },
            );
        }
        if let Some(role) = self.role_mut(node, role) {
            if role.occupant == Some(occupant) && role.state == State::Up {
                role.state = State::Crashing;
                role.failed_at = Some(now);
            }
        }
    }

    fn ended(
        &mut self,
        node: NodeId,
        role: RoleIx,
        occupant: Occupant,
        fault: Option<FaultId>,
        answer: Answer,
        now: u64,
    ) {
        // Everything below a supervisor ends before it does.
        if let Occupant::Supervisor(child) = occupant {
            self.forget(child);
        }
        let fault = fault.filter(|fault| self.faults.contains_key(fault));
        let ending = self.is_ending(node);
        let Some(state) = self.role_mut(node, role) else {
            if let Some(fault) = fault {
                self.settle(fault, Outcome::Unrecovered);
            }
            return;
        };
        if state.occupant != Some(occupant) {
            if let Some(fault) = fault {
                self.dispose(fault, answer);
            }
            return;
        }
        let was = state.state;
        let returns = state.declared.returns;
        state.occupant = None;
        state.state = State::Vacant;
        if ending {
            self.spend(node, role);
            if let Some(fault) = fault {
                self.dispose(fault, answer);
            }
            return;
        }
        match was {
            // Its restart was cut while it still ended.
            State::GaveUp | State::Taken if fault.is_none() && !self.is_awaited(node, role) => {
                self.spend(node, role);
            }
            // A restart does not start it again.
            State::Taken if fault.is_none() && !returns.crashed => {
                self.spend(node, role);
                self.advance(node, now);
            }
            State::GaveUp => self.advance(node, now),
            State::Requested(request) if !returns.after(request) => {
                self.spend(node, role);
                if let Some(fault) = fault {
                    self.dispose(fault, answer);
                }
                self.advance(node, now);
            }
            // A crash hook answers for a fault that follows the request too.
            State::Requested(_) if fault.is_some() && answer == Answer::Escalate => {
                self.give_up(node, fault, now);
            }
            State::Requested(_) if fault.is_some() && answer == Answer::GiveUp => {
                self.spend(node, role);
                if let Some(fault) = fault {
                    self.dispose(fault, answer);
                }
                self.advance(node, now);
            }
            // A `transient` role's delay applies to this too (spec 5.4).
            State::Requested(_) => self.fail(node, role, fault, !returns.stopped, now),
            State::Up if !returns.stopped => {
                self.spend(node, role);
                self.advance(node, now);
            }
            State::Up => self.fail(node, role, None, false, now),
            State::Taken if fault.is_none() => self.advance(node, now),
            State::Taken | State::Crashing => match answer {
                Answer::Escalate => self.give_up(node, fault, now),
                _ if answer != Answer::Restart || !returns.crashed => {
                    self.spend(node, role);
                    if let Some(fault) = fault {
                        self.dispose(fault, answer);
                    }
                    self.advance(node, now);
                }
                _ => self.fail(node, role, fault, true, now),
            },
            State::Vacant | State::Gone => self.spend(node, role),
        }
    }

    /// Settle a crash its own supervisor will not restart.
    fn dispose(&mut self, fault: FaultId, answer: Answer) {
        let Fault { node, role, .. } = self.faults[&fault];
        let declared = answer == Answer::GiveUp
            || self
                .role(node, role)
                .is_some_and(|role| role.declared.returns == Returns::NEVER);
        if declared {
            self.settle(fault, Outcome::Accepted);
            return;
        }
        if !self.is_ending(node) {
            self.settle(fault, Outcome::Unrecovered);
            return;
        }
        match self.heir(node) {
            Some(Heir::Recovery(recovery)) => self.assign(fault, recovery),
            Some(Heir::Settled(outcome)) => self.settle(fault, outcome),
            None => {
                let outcome = if answer == Answer::Escalate && self.stays_down(node) {
                    Outcome::Accepted
                } else {
                    Outcome::Unrecovered
                };
                self.settle(fault, outcome);
            }
        }
    }

    /// Whether `node` was made for a role that never returns.
    fn stays_down(&self, node: NodeId) -> bool {
        self.nodes
            .get(&node)
            .and_then(|node| node.parent)
            .and_then(|(parent, role)| self.role(parent, role))
            .is_some_and(|role| role.declared.returns == Returns::NEVER)
    }

    /// Who answers for `node`: the nearest supervisor at or above it whose
    /// place a restart took.
    fn heir(&self, node: NodeId) -> Option<Heir> {
        self.upward(node)
            .find_map(|at| self.nodes.get(&at).and_then(|node| node.heir))
    }

    fn settle(&mut self, fault: FaultId, outcome: Outcome) {
        if self.faults.remove(&fault).is_some() {
            self.commands.push(Command::Settle { fault, outcome });
        }
    }

    fn spend(&mut self, node: NodeId, at: RoleIx) {
        if let Some(role) = self.role_mut(node, at) {
            role.state = State::Gone;
            role.held = None;
            role.passed.clear();
            self.commands.push(Command::Spent { node, role: at });
        }
    }

    /// Ask the occupant of `role` to end for `request`.
    fn end_occupant(&mut self, node: NodeId, role: RoleIx, state: State, request: Request) {
        let Some(slot) = self.role_mut(node, role) else {
            return;
        };
        let Some(occupant) = slot.occupant else {
            return;
        };
        slot.state = state;
        match occupant {
            Occupant::Actor(actor) => self.commands.push(Command::EndActor {
                node,
                role,
                actor,
                request,
            }),
            Occupant::Supervisor(child) => self.begin_end(child, End::Asked(request)),
        }
    }

    /// Begin the end of `node`, or raise a stop already under way.
    fn begin_end(&mut self, node: NodeId, end: End) {
        let request = match end {
            End::Asked(request) => request,
            End::GaveUp => Request::Stop,
        };
        // A restart that is still constructing this supervisor answers what
        // crashed below it.
        let builder = self.builder(node).map(Heir::Recovery);
        let Some(state) = self.nodes.get_mut(&node) else {
            return;
        };
        state.heir = state.heir.or(builder);
        match state.end {
            None => state.end = Some(end),
            Some(End::Asked(Request::Stop)) if request == Request::Terminate => {
                state.end = Some(end);
            }
            // One that gave up stays so, and a terminate still cuts its stop.
            Some(End::GaveUp) if request == Request::Terminate => {}
            Some(_) => return,
        }
        state.held = false;
        let failed = state.end == Some(End::GaveUp);
        self.commands.push(Command::EndNode {
            node,
            request,
            failed,
        });
        self.pass_requests_on(node);
        let below: Vec<_> = self
            .recoveries
            .iter()
            .filter(|(_, recovery)| self.is_below(recovery.node, node))
            .map(|(id, _)| *id)
            .collect();
        for recovery in below {
            self.abandon(recovery);
        }
    }

    fn request_role(&mut self, node: NodeId, role: RoleIx, request: Held, now: u64) {
        if self.is_ending(node) {
            // Every role under a supervisor that ends is gone.
            return;
        }
        let Some(slot) = self.role(node, role) else {
            return;
        };
        let (state, returns) = (slot.state, slot.declared.returns);
        if let Some(recovery) = self.delay_of(node, role) {
            if slot.occupant.is_none() || state == State::GaveUp {
                if !returns.stopped {
                    self.decline_delayed(recovery, role, now);
                }
                return;
            }
        }
        match state {
            State::Gone => {}
            State::Requested(earlier) if !returns.after(earlier) => {}
            State::Up if !self.is_returning(node, role) => {
                let mut request = request;
                if let Some(Occupant::Supervisor(child)) =
                    self.role(node, role).and_then(|slot| slot.occupant)
                {
                    let waits = self.waits_for_crash(child);
                    if let Some(child) = self.nodes.get_mut(&child) {
                        if request.ends == Request::Stop && waits {
                            child.held = true;
                            return;
                        }
                        if child.held {
                            request.rules = Request::Stop;
                        }
                    }
                }
                if let Some(slot) = self.role_mut(node, role) {
                    slot.failed_at = Some(now);
                }
                self.end_occupant(node, role, State::Requested(request.rules), request.ends);
            }
            // The role returns, and what returns takes the request.
            State::Up
            | State::Requested(_)
            | State::Crashing
            | State::Taken
            | State::GaveUp
            | State::Vacant => {
                if let Some(slot) = self.role_mut(node, role) {
                    slot.held = Some(request.with(slot.held));
                }
            }
        }
    }

    /// Bring a request to the role that `path` reaches from `node`. Below a
    /// supervisor that is being replaced it waits for the one that returns
    /// (spec 5.10.3 rule 5).
    fn request_path(&mut self, node: NodeId, path: &[RoleIx], request: Held, now: u64) {
        let [role, below @ ..] = path else {
            return;
        };
        if below.is_empty() {
            self.request_role(node, *role, request, now);
        } else if self.is_ending(node) {
            // Every role under a supervisor that ends is gone.
        } else if let Some(child) = self.takes_requests(node, *role, below) {
            self.request_path(child, below, request, now);
        } else if matches!(self.own_ruling(node, *role), Ruling::Returning { .. }) {
            if let Some(slot) = self.role_mut(node, *role) {
                let held = request.with(slot.passed.get(below).copied());
                slot.passed.insert(below.to_vec(), held);
            }
        }
    }

    /// The supervisor below `role` that a request for `path` goes to now. One
    /// under construction takes it once it has declared the role.
    fn takes_requests(&self, node: NodeId, role: RoleIx, path: &[RoleIx]) -> Option<NodeId> {
        self.next_holder(node, role)
            .filter(|child| self.role(*child, path[0]).is_some())
    }

    /// The supervisor in `role`, or under construction for it, unless it is
    /// being replaced or ends.
    fn next_holder(&self, node: NodeId, role: RoleIx) -> Option<NodeId> {
        if self.is_taken(node, role) && self.role(node, role)?.occupant.is_some() {
            return None;
        }
        self.nodes
            .iter()
            .find(|(_, child)| child.parent == Some((node, role)) && child.end.is_none())
            .map(|(child, _)| *child)
    }

    /// `node` ends: what the roles in and below it still hold waits for its
    /// replacement. A set's member has no place there.
    fn pass_requests_on(&mut self, node: NodeId) {
        let ending: Vec<_> = self
            .nodes
            .keys()
            .copied()
            .filter(|at| self.is_below(*at, node))
            .collect();
        // Each supervisor is made after the one above it.
        for at in ending.into_iter().rev() {
            // A stop that a supervisor holds is addressed to its role too.
            self.pass_on_stop(at);
            let Some(state) = self.nodes.get_mut(&at) else {
                continue;
            };
            let parent = state.parent;
            let mut waiting = Vec::new();
            for (role, slot) in &mut state.roles {
                let held = slot.held.take().filter(|_| !slot.declared.set);
                waiting.extend(held.map(|held| (vec![*role], held)));
                for (below, held) in std::mem::take(&mut slot.passed) {
                    waiting.push(([vec![*role], below].concat(), held));
                }
            }
            if let Some(slot) = parent.and_then(|(parent, role)| self.role_mut(parent, role)) {
                for (path, held) in waiting {
                    let held = held.with(slot.passed.get(&path).copied());
                    slot.passed.insert(path, held);
                }
            }
        }
    }

    fn request_node(&mut self, node: NodeId, request: Request, now: u64) {
        let Some(state) = self.nodes.get(&node) else {
            return;
        };
        if let Some((parent, role)) = state.parent {
            let holds = self
                .role(parent, role)
                .is_some_and(|slot| slot.occupant == Some(Occupant::Supervisor(node)));
            if holds && state.end.is_none() && !self.is_ending(parent) {
                self.request_role(parent, role, Held::new(request), now);
                return;
            }
        } else if state.end.is_none() && request == Request::Stop && self.waits_for_crash(node) {
            if let Some(state) = self.nodes.get_mut(&node) {
                state.held = true;
            }
            return;
        }
        self.begin_end(node, End::Asked(request));
    }

    /// Whether a stop of `node` waits: a crash below it is still being ruled
    /// on or restarted. One waiting out a delay does not hold a stop.
    fn waits_for_crash(&self, node: NodeId) -> bool {
        self.faults.values().any(|fault| match fault.owner {
            None => self.is_below(fault.node, node),
            Some(owner) => self.recoveries.get(&owner).is_some_and(|recovery| {
                self.is_below(recovery.node, node)
                    && !matches!(recovery.phase, Phase::Delayed { .. })
            }),
        })
    }

    /// Apply each request whose wait is over.
    fn apply_held(&mut self, now: u64) {
        loop {
            let ready = self
                .nodes
                .iter()
                .find(|(id, node)| node.held && !self.waits_for_crash(**id))
                .map(|(id, _)| *id);
            if let Some(node) = ready {
                self.release_stop(node);
                continue;
            }
            let ready = self.nodes.iter().find_map(|(id, node)| {
                node.roles.iter().find_map(|(role, slot)| {
                    let mut paths = slot.passed.keys();
                    let path = paths.find(|path| self.takes_requests(*id, *role, path).is_some());
                    path.map(|path| (*id, *role, path.clone()))
                })
            });
            if let Some((node, role, path)) = ready {
                let waiting = self.role_mut(node, role).map(|slot| &mut slot.passed);
                if let Some(request) = waiting.and_then(|passed| passed.remove(&path)) {
                    let child = self.next_holder(node, role).expect("it takes the request");
                    self.request_path(child, &path, request, now);
                }
                continue;
            }
            let ready = self.nodes.iter().find_map(|(id, node)| {
                node.roles
                    .iter()
                    .find(|(role, slot)| {
                        slot.held.is_some()
                            && (self.delay_of(*id, **role).is_some()
                                || (slot.state == State::Up && !self.is_returning(*id, **role)))
                    })
                    .map(|(role, _)| (*id, *role))
            });
            let Some((node, role)) = ready else {
                return;
            };
            let held = self.role_mut(node, role).and_then(|slot| slot.held.take());
            if let Some(request) = held {
                self.request_role(node, role, request, now);
            }
        }
    }

    /// A role that is gone takes what waited for it along, or a supervisor
    /// further up would hand that to its replacement.
    fn drop_spent_requests(&mut self) {
        let spent: Vec<_> = self
            .nodes
            .iter()
            .flat_map(|(node, state)| {
                state
                    .roles
                    .iter()
                    .map(move |(role, slot)| (node, role, slot))
            })
            .filter(|(node, role, slot)| {
                (slot.held.is_some() || !slot.passed.is_empty())
                    && self.own_ruling(**node, **role) == Ruling::Gone
            })
            .map(|(node, role, _)| (*node, *role))
            .collect();
        for (node, role) in spent {
            if let Some(slot) = self.role_mut(node, role) {
                slot.held = None;
                slot.passed.clear();
            }
        }
    }

    /// Carry out the stop `node` holds.
    fn release_stop(&mut self, node: NodeId) {
        let Some(state) = self.nodes.get_mut(&node) else {
            return;
        };
        state.held = false;
        match state.parent {
            Some((parent, role)) => {
                self.end_occupant(parent, role, State::Requested(Request::Stop), Request::Stop);
            }
            None => self.begin_end(node, End::Asked(Request::Stop)),
        }
    }

    fn program_end(&mut self, now: u64) {
        let building: Vec<_> = self
            .recoveries
            .iter()
            .filter(|(_, recovery)| matches!(recovery.phase, Phase::Building { .. }))
            .map(|(id, _)| *id)
            .collect();
        for recovery in building {
            let node = self.recoveries[&recovery].node;
            self.abandon(recovery);
            self.resume_waiting(node, now);
        }
        let held: Vec<_> = self
            .nodes
            .iter()
            .filter(|(_, node)| node.held)
            .map(|(id, _)| *id)
            .collect();
        for node in held {
            self.release_stop(node);
        }
    }

    /// Forget a set member's role, whose slot another member can use now.
    pub(crate) fn retire(&mut self, node: NodeId, role: RoleIx) {
        if let Some(node) = self.nodes.get_mut(&node) {
            node.roles.remove(&role);
        }
    }

    /// Drop `node` and everything below it.
    fn forget(&mut self, node: NodeId) {
        let below: BTreeSet<_> = self
            .nodes
            .keys()
            .copied()
            .filter(|at| self.is_below(*at, node))
            .collect();
        self.nodes.retain(|at, _| !below.contains(at));
    }
}

impl Returns {
    /// A `temporary` role.
    pub(crate) const NEVER: Self = Self {
        stopped: false,
        terminated: false,
        crashed: false,
    };
}
