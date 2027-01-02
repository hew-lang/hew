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

mod faults;
mod recoveries;
mod recovery;
mod roles;
mod view;

#[cfg(test)]
mod explore;
#[cfg(test)]
mod growth;

use std::collections::{BTreeMap, BTreeSet};
use std::num::NonZeroU64;

use faults::{Fault, Faults};
pub use recoveries::{Phase, RecoveryId};
use recoveries::{Plan, Recoveries, Recovery, Stage};
#[cfg(any(test, feature = "count-looks"))]
pub use roles::LOOKS;
use roles::{Role, Roles};
pub use view::Ruling;

/// One supervisor incarnation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct NodeId(pub u64);

/// A role of one supervisor, never given to another role.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RoleIx(pub u64);

/// One armed delay.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ArmingId(pub u64);

/// The record of one supervised crash. A crash whose record could not be
/// reserved has none, and the process already counts it as unrecovered.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FaultId(pub NonZeroU64);

impl FaultId {
    /// The record numbered `raw`, or `None` for a crash that has none.
    pub fn new(raw: u64) -> Option<Self> {
        NonZeroU64::new(raw).map(Self)
    }
}

/// What holds a role.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Occupant {
    Actor(u64),
    Supervisor(NodeId),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Request {
    Stop,
    Terminate,
}

/// What an `#[on(crash)]` hook answered; a child without one answers
/// `Restart`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Answer {
    Restart,
    GiveUp,
    Escalate,
}

/// How a crash settles.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Outcome {
    Recovered,
    /// The program declared that the child stays down.
    Accepted,
    Unrecovered,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Strategy {
    OneForOne,
    OneForAll,
    RestForOne,
}

/// The ends a role comes back from.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Returns {
    pub stopped: bool,
    pub terminated: bool,
    pub crashed: bool,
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
pub struct Declared {
    pub returns: Returns,
    /// The declaration the role belongs to; every member of a set shares one.
    pub declaration: u32,
    pub set: bool,
    /// The role's place in start order.
    pub start: u32,
    pub backoff: Option<Backoff>,
    /// Its actor is `#[background]`, or every child of its supervisor is:
    /// nothing that it alone does holds the program (spec 5.9.1). The book
    /// learns it of a supervisor once that has started.
    pub background: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Backoff {
    pub initial: u64,
    pub maximum: u64,
    delay: u64,
    installed: Option<u64>,
}

impl Backoff {
    #[must_use]
    pub fn new(initial: u64, maximum: u64) -> Self {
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

/// A request that waits for the incarnation that returns.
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

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct Failing {
    /// When it began, which is when its restart counts.
    since: u64,
    /// The budget was spent before its turn, and no restart was about to take
    /// the role. It reads as gone since, so no later restart brings it back.
    beyond: bool,
    /// It began while a stop waited. Only a restart that the stop waits for
    /// brings the role back.
    late: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Node {
    /// The role this supervisor was made for. Known before its construction
    /// starts and never changed; a supervisor without one is a root.
    parent: Option<(NodeId, RoleIx)>,
    strategy: Strategy,
    intensity: u64,
    window: u64,
    /// When each restart it still counts was charged, in order.
    restarts: Vec<u64>,
    /// The roles that fail and have yet to return.
    failing: BTreeMap<RoleIx, Failing>,
    /// The first role its budget could not restart, and the restarts it had
    /// made. It gives up once no construction is under way.
    refused: Option<(RoleIx, u64)>,
    /// The roles that failed late, with the crashes of each and what their
    /// hooks answered. They stay down until a restart takes them along or this
    /// supervisor ends.
    late: BTreeMap<RoleIx, Vec<(FaultId, Answer)>>,
    /// Its children are still being started for the first time.
    starting: bool,
    end: Option<End>,
    heir: Option<Heir>,
    /// A stop waiting for the crashes below to be answered.
    held: bool,
    /// A terminate ended it, or cut the end already under way.
    terminated: bool,
    roles: Roles,
}

#[derive(Clone, Debug)]
pub enum Event {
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
        /// Each set it declares, empty or not, is of `#[background]` actors.
        background_sets: bool,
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
pub enum Built {
    Up(Occupant),
    /// The replacement faulted in its `init`, which is a crash of its role
    /// (spec 5.5).
    Faulted(Option<FaultId>),
    /// It was cancelled, or its declaration is gone.
    Nothing,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Command {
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
        request: Request,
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
        /// A `#[background]` child raised it.
        background: bool,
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
    /// `fault` came after a stop was requested, and no restart that the stop
    /// waited for answered it. It settles next.
    Declined {
        fault: FaultId,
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
pub enum Admission {
    Joined,
    /// A restart is under way, and the member joins what it leaves.
    Wait,
    /// The supervisor is stopping, or was asked to.
    Refused,
}

/// The supervisors of one tree.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub struct Forest {
    nodes: BTreeMap<NodeId, Node>,
    /// The top-level supervisor.
    root: Option<NodeId>,
    faults: Faults,
    recoveries: Recoveries,
    /// The requests that wait for a role to return, by its path from the
    /// supervisor that holds them. One for a role further down waits there for
    /// a supervisor to return.
    waiting: BTreeMap<(NodeId, Vec<RoleIx>), Held>,
    /// This event may have settled any request in `waiting`, not only those for
    /// the member it is about and the roles that restarts let go.
    all_changed: bool,
    next: u64,
    cut: bool,
    commands: Vec<Command>,
}

impl Node {
    fn has_spent_budget(&self) -> bool {
        self.restarts.len() as u64 >= self.intensity
    }
}

impl Forest {
    /// Apply one event at time `now`, and return what it leaves to do.
    #[must_use]
    pub fn apply(&mut self, event: Event, now: u64) -> Vec<Command> {
        let member = self.member_of(&event);
        match event {
            Event::Created {
                node,
                parent,
                strategy,
                intensity,
                window,
            } => {
                if parent.is_none() {
                    self.root = Some(node);
                }
                self.nodes.insert(
                    node,
                    Node {
                        parent,
                        strategy,
                        intensity,
                        window,
                        restarts: Vec::new(),
                        failing: BTreeMap::new(),
                        refused: None,
                        late: BTreeMap::new(),
                        starting: true,
                        end: None,
                        heir: None,
                        held: false,
                        terminated: false,
                        roles: Roles::default(),
                    },
                );
            }
            Event::Declared {
                node,
                role,
                declared,
            } => {
                if let Some(node) = self.nodes.get_mut(&node) {
                    node.roles.declare(role, declared);
                }
            }
            Event::Installed {
                node,
                role,
                occupant,
            } => self.install(node, role, occupant, now),
            Event::Started {
                node,
                background_sets,
            } => self.started(node, background_sets, now),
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
                if self.is_up(node, role, occupant) {
                    self.set_state(node, role, State::Requested(request));
                    self.begin_failing(node, role, now);
                }
            }
            Event::RequestNode { node, request } => self.request_node(node, request, now),
            Event::Ending { node } => self.begin_end(node, End::Asked(Request::Stop)),
            Event::ProgramEnd => self.program_end(now),
            Event::Cut => self.cut_all(),
            Event::CutNothing => self.cut = false,
            Event::Released { node } => self.forget(node),
        }
        self.follow_up(member, now);
        std::mem::take(&mut self.commands)
    }

    fn started(&mut self, node: NodeId, background_sets: bool, now: u64) {
        if let Some(state) = self.nodes.get_mut(&node) {
            state.starting = false;
            self.mark_background(node, background_sets);
            self.resume_waiting(node, now);
        }
    }

    fn cut_all(&mut self) {
        self.cut = true;
        let all: Vec<_> = self.recoveries.walk().map(|(id, _)| id).collect();
        for recovery in all {
            self.abandon(recovery);
        }
    }

    /// The set member that `event` is about and nothing else.
    fn member_of(&self, event: &Event) -> Option<(NodeId, RoleIx)> {
        let (node, role) = match event {
            Event::Crashed { node, role, .. }
            | Event::Ended { node, role, .. }
            | Event::Built { node, role, .. }
            | Event::EndBegun { node, role, .. } => (*node, *role),
            Event::RequestRole { node, path, .. } => match path[..] {
                [role] => (*node, role),
                _ => return None,
            },
            _ => return None,
        };
        let slot = self.role(node, role)?;
        slot.declared.set.then_some((node, role))
    }

    /// What an event can change besides what it says. It is about `member`
    /// alone, if there is one.
    fn follow_up(&mut self, member: Option<(NodeId, RoleIx)>, now: u64) {
        self.all_changed |= member.is_none();
        self.recoveries.released.extend(member);
        self.apply_held(now);
        self.drop_spent_requests();
        self.all_changed = false;
        self.recoveries.released.clear();
        // An event can take away what was to bring a role back. No parent
        // takes over from the top-level supervisor alone, and once that ends,
        // no role returns.
        let root = self.root.filter(|root| !self.is_ending(*root));
        let Some(root) = root else {
            return;
        };
        match member {
            // No other role returns because of a member.
            Some((node, role)) if node == root => self.rule_out_failing(root, [role]),
            _ => self.rule_out_all_failing(root),
        }
    }

    /// Take in a set member whose `init` returned, as the occupant of a new
    /// `role`. The answer and the member's place are one step, so no stop
    /// comes between them.
    pub fn admit(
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
        let restarting = [Stage::Refused, Stage::Granted, Stage::Active]
            .into_iter()
            .any(|stage| self.recoveries.first(node, stage).is_some());
        let Some(state) = self.nodes.get_mut(&node) else {
            return Admission::Refused;
        };
        if state.starting || restarting {
            return Admission::Wait;
        }
        state.roles.declare(role, declared);
        self.install(node, role, Occupant::Actor(actor), now);
        Admission::Joined
    }

    /// Whether `node` takes in no more members: it, or a supervisor above it,
    /// ends or was asked to (spec 5.1). A stop held behind a restart counts,
    /// because that restart may wait on the start. So does a construction whose
    /// restart was cut.
    #[must_use]
    pub fn refuses_starts(&self, node: NodeId) -> bool {
        self.upward(node).any(|at| {
            self.nodes.get(&at).is_none_or(|state| {
                state.end.is_some()
                    || state.held
                    || state.parent.is_some_and(|(parent, role)| {
                        self.awaits_request(parent, role) || self.is_orphaned(at)
                    })
            })
        })
    }

    /// Whether nothing below `node` restarts any more.
    fn is_closing(&self, node: NodeId) -> bool {
        self.is_ending(node) || self.is_abandoned(node)
    }

    /// Whether `node` is part of a replacement whose role is spent. It ends once
    /// it is constructed.
    fn is_abandoned(&self, node: NodeId) -> bool {
        self.path_above(node).any(|(parent, role)| {
            self.role(parent, role)
                .is_some_and(|slot| slot.state == State::Gone)
        })
    }

    /// The role that `node` was made for, and that of each supervisor above it.
    fn path_above(&self, node: NodeId) -> impl Iterator<Item = (NodeId, RoleIx)> + '_ {
        let parent = self.nodes.get(&node).and_then(|state| state.parent);
        parent.into_iter().flat_map(|role| self.path(role))
    }

    /// Whether no role waits for `node`, which is under construction.
    fn is_orphaned(&self, node: NodeId) -> bool {
        let parent = self.nodes.get(&node).and_then(|state| state.parent);
        parent.is_some_and(|(parent, role)| {
            !self.holds(parent, role, Occupant::Supervisor(node))
                && self.own_ruling(parent, role) == Ruling::Gone
        })
    }

    fn role(&self, node: NodeId, role: RoleIx) -> Option<&Role> {
        self.nodes.get(&node)?.roles.get(role)
    }

    /// Whether `role` holds `occupant`, which has no reason to end yet.
    fn is_up(&self, node: NodeId, role: RoleIx, occupant: Occupant) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.occupant == Some(occupant) && slot.state == State::Up)
    }

    fn set_state(&mut self, node: NodeId, role: RoleIx, state: State) {
        if let Some(node) = self.nodes.get_mut(&node) {
            node.roles.set_state(role, state);
        }
    }

    /// `node` and each supervisor above it.
    fn upward(&self, node: NodeId) -> impl Iterator<Item = NodeId> + '_ {
        std::iter::successors(Some(node), |at| Some(self.nodes.get(at)?.parent?.0))
    }

    #[must_use]
    pub fn is_below(&self, node: NodeId, above: NodeId) -> bool {
        self.upward(node).any(|at| at == above)
    }

    /// Whether `node` or a supervisor above it has begun to end.
    #[must_use]
    pub fn is_ending(&self, node: NodeId) -> bool {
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
        let crashed = self.faults.of(occupant).is_some();
        let vacant = self
            .role(node, role)
            .is_some_and(|slot| slot.state == State::Vacant && slot.occupant.is_none());
        if ending || !vacant {
            self.discard(node, occupant);
            return;
        }
        if let Some(state) = self.nodes.get_mut(&node) {
            state.roles.install(role, occupant, crashed, now);
            state.failing.remove(&role);
        }
        if crashed {
            self.begin_failing(node, role, now);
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
        if let Some(slot) = self.role(node, role) {
            let state = if slot.declared.returns == Returns::NEVER {
                State::Requested(Request::Stop)
            } else {
                State::GaveUp
            };
            self.set_state(node, role, state);
        }
    }

    /// End a replacement that no role waits for any more. Its `init` has
    /// returned, so only a terminate or the cut leaves out its stop hook.
    fn discard(&mut self, node: NodeId, occupant: Occupant) {
        let request = self.end_of_late_child(node);
        match occupant {
            Occupant::Actor(actor) => {
                self.commands.push(Command::DiscardActor { actor, request });
            }
            Occupant::Supervisor(below) => self.begin_end(below, End::Asked(request)),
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
            let late = self.holds_stop(node);
            self.faults.insert(
                fault,
                Fault {
                    node,
                    role,
                    occupant: Some(occupant),
                    late,
                    background: self.is_background(node, role),
                    owner: None,
                },
            );
        }
        if self.is_up(node, role, occupant) {
            self.set_state(node, role, State::Crashing);
            self.begin_failing(node, role, now);
        }
    }

    /// Whether a request to end `node`, or a supervisor above it, waits for
    /// restarts under way.
    fn holds_stop(&self, node: NodeId) -> bool {
        self.upward(node).any(|at| {
            self.nodes.get(&at).is_some_and(|state| {
                state.held
                    || state
                        .parent
                        .is_some_and(|(parent, role)| self.awaits_request(parent, role))
            })
        })
    }

    /// Whether a request to end `role` waits for its restart.
    fn awaits_request(&self, node: NodeId, role: RoleIx) -> bool {
        self.waiting.contains_key(&(node, vec![role]))
    }

    /// From here on `role` stays gone, if it reads so.
    fn rule_out(&mut self, node: NodeId, role: RoleIx) {
        let failing = &self.nodes[&node].failing;
        let late = failing.get(&role).is_some_and(|failing| failing.late);
        let beyond = !late && !self.can_return(node, role);
        let state = self.nodes.get_mut(&node);
        if let Some(failing) = state.and_then(|state| state.failing.get_mut(&role)) {
            failing.beyond = beyond;
        }
    }

    fn begin_failing(&mut self, node: NodeId, role: RoleIx, now: u64) {
        // A replacement can crash before its role holds it.
        let occupant = self.role(node, role).and_then(|slot| slot.occupant);
        let late = occupant
            .and_then(|occupant| self.faults.of(occupant))
            .map_or_else(|| self.holds_stop(node), |fault| fault.late);
        if let Some(state) = self.nodes.get_mut(&node) {
            let failing = Failing {
                since: now,
                beyond: false,
                late,
            };
            state.failing.insert(role, failing);
        }
        self.rule_out(node, role);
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
        let fault = fault.filter(|fault| self.faults.contains(*fault));
        let ending = self.is_closing(node);
        let Some(state) = self.role(node, role) else {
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
        let late = self.ends_late(node, role, fault, was);
        let ruled_out = self.is_ruled_out(node, role);
        if let Some(state) = self.nodes.get_mut(&node) {
            state.roles.vacate(role);
        }
        if ending {
            self.spend(node, role);
            if let Some(fault) = fault {
                self.dispose(fault, answer);
            }
            return;
        }
        let returns_after = match was {
            State::Up => returns.stopped,
            State::Requested(request) => returns.after(request),
            _ => returns.crashed,
        };
        match was {
            State::Up | State::Requested(_) | State::Crashing | State::Taken if late => {
                let declared = fault.is_some() && answer == Answer::GiveUp;
                if returns_after && !declared && !ruled_out {
                    self.fail_late(node, role, fault.map(|fault| (fault, answer)));
                } else {
                    self.spend(node, role);
                    if let Some(fault) = fault {
                        self.dispose(fault, answer);
                    }
                }
                self.advance(node, now);
            }
            // Its restart was cut while it still ended.
            State::Taken if fault.is_none() && !self.is_awaited(node, role) => {
                self.spend(node, role);
            }
            State::GaveUp if fault.is_none() && !self.returns_by_restart(node, role) => {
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

    /// Whether `role` began to fail with no restart left for it: it stays gone,
    /// also when its occupant crashes before its end is over.
    pub(crate) fn is_ruled_out(&self, node: NodeId, role: RoleIx) -> bool {
        let failing = &self.nodes[&node].failing;
        failing.get(&role).is_some_and(|failing| failing.beyond)
    }

    /// Whether what ends in `role`, which `was` in this state, failed while a
    /// stop waited.
    fn ends_late(&self, node: NodeId, role: RoleIx, fault: Option<FaultId>, was: State) -> bool {
        match (fault, self.nodes[&node].failing.get(&role)) {
            (Some(fault), _) => self.faults[&fault].late,
            (None, Some(failing)) => failing.late,
            (None, None) => was == State::Up && self.holds_stop(node),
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
        if !self.is_closing(node) {
            if self.faults[&fault].late {
                // The replacement of its supervisor would still answer it.
                self.leave_late(node, role, Some((fault, answer)));
            } else {
                self.settle(fault, Outcome::Unrecovered);
            }
            return;
        }
        let unanswered = if answer == Answer::Escalate && self.stays_down(node) {
            Outcome::Accepted
        } else {
            Outcome::Unrecovered
        };
        match self.heir(node).unwrap_or(Heir::Settled(unanswered)) {
            Heir::Recovery(recovery) => self.assign(fault, recovery),
            Heir::Settled(outcome) => self.settle(fault, outcome),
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
    /// place a restart took, or that a restart is constructing.
    fn heir(&self, node: NodeId) -> Option<Heir> {
        self.upward(node).find_map(|at| {
            let heir = self.nodes.get(&at)?.heir;
            heir.or_else(|| self.builder(at).map(Heir::Recovery))
        })
    }

    fn settle(&mut self, fault: FaultId, outcome: Outcome) {
        if let Some(crash) = self.faults.remove(fault) {
            // Once a restart answers it, the stop is not why it is lost.
            if crash.late && crash.owner.is_none() && outcome == Outcome::Unrecovered {
                self.commands.push(Command::Declined { fault });
            }
            self.commands.push(Command::Settle {
                fault,
                outcome,
                background: crash.background,
            });
        }
    }

    fn spend(&mut self, node: NodeId, at: RoleIx) {
        if self.role(node, at).is_some() {
            if let Some(state) = self.nodes.get_mut(&node) {
                state.roles.set_state(at, State::Gone);
                state.failing.remove(&at);
            }
            self.drop_requests(node, at);
            self.commands.push(Command::Spent { node, role: at });
            self.leave_restarts(node, at);
            self.leave_replacement(node, at);
        }
    }

    /// Ask the occupant of `role` to end for `request`.
    fn end_occupant(&mut self, node: NodeId, role: RoleIx, state: State, request: Request) {
        let Some(occupant) = self.role(node, role).and_then(|slot| slot.occupant) else {
            return;
        };
        self.set_state(node, role, state);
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
        self.all_changed = true;
        state.held = false;
        state.terminated |= request == Request::Terminate;
        let failed = state.end == Some(End::GaveUp);
        self.commands.push(Command::EndNode {
            node,
            request,
            failed,
        });
        self.pass_requests_on(node);
        self.abandon_below(node);
        self.end_late(node);
    }

    /// Nothing in or below `node` can answer a late crash any more.
    fn end_late(&mut self, node: NodeId) {
        let ending: Vec<_> = self
            .nodes
            .keys()
            .copied()
            .filter(|at| self.is_below(*at, node))
            .collect();
        for at in ending {
            let late = self.nodes.get_mut(&at);
            let late = late.map(|state| std::mem::take(&mut state.late));
            for (role, faults) in late.into_iter().flatten() {
                let slot = self.role(at, role);
                if slot.is_some_and(|slot| slot.state == State::Vacant) {
                    self.spend(at, role);
                }
                for (fault, answer) in faults {
                    self.dispose(fault, answer);
                }
            }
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
                self.begin_failing(node, role, now);
                self.end_occupant(node, role, State::Requested(request.rules), request.ends);
            }
            // The role returns, and what returns takes the request.
            State::Up
            | State::Requested(_)
            | State::Crashing
            | State::Taken
            | State::GaveUp
            | State::Vacant => {
                self.wait(node, vec![role], request);
            }
        }
    }

    /// Hold `request` until the role that `path` reaches from `node` returns.
    fn wait(&mut self, node: NodeId, path: Vec<RoleIx>, request: Held) {
        let slot = self.waiting.entry((node, path)).or_insert(request);
        *slot = request.with(Some(*slot));
    }

    /// The paths of the requests that wait for `role` or a role below it.
    fn requests_at(
        &self,
        node: NodeId,
        role: RoleIx,
    ) -> impl Iterator<Item = &(NodeId, Vec<RoleIx>)> {
        self.waiting
            .range((node, vec![role])..)
            .map(|(at, _)| at)
            .take_while(move |(at, path)| *at == node && path[0] == role)
    }

    /// `role` is gone, and what waited for it goes along.
    fn drop_requests(&mut self, node: NodeId, role: RoleIx) {
        let dropped: Vec<_> = self.requests_at(node, role).cloned().collect();
        for at in dropped {
            self.waiting.remove(&at);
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
            self.wait(node, path.to_vec(), request);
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
        let taken = self.is_taken(node, role) && self.role(node, role)?.occupant.is_some();
        if taken || self.own_ruling(node, role) == Ruling::Gone {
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
            let below: Vec<_> = self
                .waiting
                .extract_if(.., |(node, _), _| *node == at)
                .collect();
            let Some((parent, role)) = self.nodes.get(&at).and_then(|state| state.parent) else {
                continue;
            };
            if self.role(parent, role).is_none() {
                continue;
            }
            for ((_, path), held) in below {
                let member = |role| self.role(at, role).is_some_and(|slot| slot.declared.set);
                if path.len() > 1 || !member(path[0]) {
                    self.wait(parent, [vec![role], path].concat(), held);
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
    /// on or restarted. One waiting out a delay does not hold a stop, and
    /// neither does one that came after a stop.
    fn waits_for_crash(&self, node: NodeId) -> bool {
        let holds = |fault: &Fault| match fault.owner {
            None => self.is_below(fault.node, node),
            Some(owner) => self.recoveries.get(owner).is_some_and(|recovery| {
                self.is_below(recovery.node, node)
                    && !matches!(recovery.phase, Phase::Delayed { .. })
            }),
        };
        let mut faults = self.faults.walk();
        faults.any(|(_, fault)| !fault.late && holds(fault))
    }

    /// The waiting requests that this event may have settled, in order.
    /// Thousands can wait, so it looks at all of them only if it must.
    fn changed_requests(&self) -> impl Iterator<Item = &(NodeId, Vec<RoleIx>)> {
        let all = self.all_changed.then(|| self.waiting.keys());
        let some = (!self.all_changed).then(|| self.recoveries.released.iter());
        let some = some.into_iter().flatten();
        let some = some.flat_map(|(node, role)| self.requests_at(*node, *role));
        all.into_iter().flatten().chain(some)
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
                self.release_stop(node, now);
                continue;
            }
            // One for a role further down goes to a supervisor that is back.
            let ready = self.changed_requests().find_map(|(node, path)| {
                let below = path.get(1..).filter(|below| !below.is_empty())?;
                let child = self.takes_requests(*node, path[0], below)?;
                Some((child, (*node, path.clone())))
            });
            if let Some((child, at)) = ready {
                if let Some(request) = self.waiting.remove(&at) {
                    self.request_path(child, &at.1[1..], request, now);
                }
                continue;
            }
            let ready = self.changed_requests().find(|(node, path)| {
                let [role] = path[..] else { return false };
                self.delay_of(*node, role).is_some()
                    || (self
                        .role(*node, role)
                        .is_some_and(|slot| slot.state == State::Up)
                        && !self.is_returning(*node, role))
            });
            let Some(at) = ready.cloned() else {
                return;
            };
            if let Some(request) = self.waiting.remove(&at) {
                self.request_role(at.0, at.1[0], request, now);
            }
        }
    }

    /// A role that is gone takes what waited for it along, or a supervisor
    /// further up would hand that to its replacement.
    fn drop_spent_requests(&mut self) {
        let spent: Vec<_> = self
            .changed_requests()
            .filter(|(node, path)| self.own_ruling(*node, path[0]) == Ruling::Gone)
            .cloned()
            .collect();
        for at in spent {
            self.waiting.remove(&at);
        }
    }

    /// Carry out the stop `node` holds.
    fn release_stop(&mut self, node: NodeId, now: u64) {
        let Some(state) = self.nodes.get_mut(&node) else {
            return;
        };
        state.held = false;
        match state.parent {
            Some((parent, role)) => {
                self.begin_failing(parent, role, now);
                self.end_occupant(parent, role, State::Requested(Request::Stop), Request::Stop);
            }
            None => self.begin_end(node, End::Asked(Request::Stop)),
        }
    }

    fn program_end(&mut self, now: u64) {
        let building: Vec<_> = self
            .recoveries
            .walk()
            .filter(|(_, recovery)| matches!(recovery.phase, Phase::Building { .. }))
            .map(|(id, _)| id)
            .collect();
        for recovery in building {
            // It may be gone with its supervisor, which one further up took.
            let Some(state) = self.recoveries.get(recovery) else {
                continue;
            };
            let node = state.node;
            if let Phase::Building { role } = state.phase {
                // Its last replacement may have failed already, for a restart
                // that is yet to run.
                let others = self.recoveries.of(node, role);
                let failed: Vec<_> = others
                    .filter(|(id, other)| *id != recovery && other.failed.contains(&role))
                    .map(|(id, _)| id)
                    .collect();
                for failed in failed {
                    self.decline_delayed(failed, role, now);
                }
            }
            self.abandon(recovery);
            self.resume_waiting(node, now);
        }
        // What waited for these restarts is now a supervisor's to hold.
        self.apply_held(now);
        let held: Vec<_> = self
            .nodes
            .iter()
            .filter(|(_, node)| node.held)
            .map(|(id, _)| *id)
            .collect();
        for node in held {
            self.release_stop(node, now);
        }
    }

    /// Forget a set member's role, whose slot another member can use now.
    pub fn retire(&mut self, node: NodeId, role: RoleIx) {
        if let Some(state) = self.nodes.get_mut(&node) {
            state.roles.remove(role);
            state.failing.remove(&role);
        }
        self.drop_requests(node, role);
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
        self.waiting.retain(|(at, _), _| !below.contains(at));
    }
}

impl Returns {
    /// A `temporary` role.
    pub const NEVER: Self = Self {
        stopped: false,
        terminated: false,
        crashed: false,
    };
}
