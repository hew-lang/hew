//! Every ordering of small supervision trees, driven through the real
//! [`Forest::apply`].
//!
//! [`World`] stands in for the runtime: actors that run, crash and end,
//! constructions that finish or fail, and timers. From each state it takes
//! every step that could come next. A command takes effect at once, but
//! nothing it asks for is prompt: an actor told to end may crash first, a
//! cancelled construction may complete, and a disarmed timer may fire, which
//! are the outcomes a late command leads to.
//!
//! The expectations come from the specification, not from the state machine:
//! what a restart may do is checked on each step, and what must have happened
//! is checked wherever only the outside world could move next.

use std::collections::HashSet;
use std::hash::{Hash, Hasher};
use std::rc::Rc;
use std::sync::atomic::{AtomicUsize, Ordering};

use rustc_hash::FxHasher;

use super::*;

#[path = "random.rs"]
mod random;

#[derive(Clone, Copy, Debug, PartialEq)]
enum Kind {
    Permanent,
    Transient,
    Temporary,
}
use Kind::{Permanent, Temporary, Transient};

#[allow(
    clippy::struct_excessive_bools,
    reason = "each is an independent mark of the declaration"
)]
#[derive(Clone, Debug)]
struct Child {
    kind: Kind,
    delayed: bool,
    set: bool,
    /// A member the program starts once the supervisor runs. Such children
    /// come last.
    later: bool,
    background: bool,
    nested: Option<Shape>,
}

impl Child {
    fn declared(&self, role: RoleIx) -> Declared {
        let place = u32::try_from(role.0).expect("a small tree");
        Declared {
            returns: Returns {
                stopped: self.kind == Permanent,
                terminated: self.kind == Permanent || (self.kind == Transient && !self.set),
                crashed: self.kind != Temporary,
            },
            declaration: place,
            set: self.set,
            start: place,
            backoff: self.delayed.then(|| Backoff::new(1, 1)),
            background: self.background,
        }
    }
}

#[derive(Clone, Debug)]
struct Shape {
    strategy: Strategy,
    intensity: u64,
    children: Vec<Child>,
}

fn actor(kind: Kind) -> Child {
    Child {
        kind,
        delayed: false,
        set: false,
        later: false,
        background: false,
        nested: None,
    }
}

fn nested(kind: Kind, shape: Shape) -> Child {
    Child {
        nested: Some(shape),
        ..actor(kind)
    }
}

fn delayed(child: Child) -> Child {
    Child {
        delayed: true,
        ..child
    }
}

fn background(child: Child) -> Child {
    Child {
        background: true,
        ..child
    }
}

fn member(child: Child) -> Child {
    Child { set: true, ..child }
}

fn later(child: Child) -> Child {
    Child {
        later: true,
        ..member(child)
    }
}

fn tree(strategy: Strategy, intensity: u64, children: Vec<Child>) -> Shape {
    Shape {
        strategy,
        intensity,
        children,
    }
}

fn has_delay(shape: &Shape) -> bool {
    shape
        .children
        .iter()
        .any(|child| child.delayed || child.nested.as_ref().is_some_and(has_delay))
}

/// What the outside world may still do in one exploration.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
struct Budget {
    crashes: u32,
    /// Replacements that fault in `init`.
    failures: u32,
    /// Members the program starts.
    joins: u32,
    role_requests: Vec<Request>,
    node_requests: Vec<Request>,
    program_end: bool,
    cut: bool,
    /// Times the clock may pass the restart window.
    windows: u32,
}

struct Case {
    name: String,
    shape: Shape,
    budget: Budget,
    answers: Vec<Answer>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Actor {
    node: NodeId,
    role: RoleIx,
    asked: Option<Request>,
    /// It crashed and its end is not yet reported.
    crashed: Option<FaultId>,
    reported: bool,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Sup {
    path: Vec<usize>,
    parent: Option<(NodeId, RoleIx)>,
    /// The next child its construction starts; none once that is over.
    building: Option<usize>,
    failed: bool,
    /// It failed because an `init` below it faulted.
    faulted: bool,
    asked: Option<Request>,
    /// What the teardown of the supervisor above it asked of it.
    told: Option<Request>,
    reported: bool,
}

/// One construction a restart asked for.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Build {
    recovery: RecoveryId,
    node: NodeId,
    role: RoleIx,
    /// The supervisor under construction, for a nested role.
    child: Option<NodeId>,
    /// The restart no longer wants it, and it has yet to wind down.
    cancelled: bool,
}

/// When a crash came.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum When {
    /// In an `init`, which ends the restart or the construction it is part of.
    Init,
    /// While a stop waited.
    Late,
    Before,
}

/// What the run has seen, for the checks.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Raised {
    path: Vec<(NodeId, RoleIx)>,
    answer: Option<Answer>,
    /// Nothing had asked anything to end when it was raised.
    undisturbed: bool,
    /// Its supervisor had started every child.
    started: bool,
    when: When,
    /// A restart has brought the role back since, and the one that answers for
    /// the crash has not taken it again because a sibling failed.
    replaced: bool,
    outcome: Option<Outcome>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct World {
    forest: Forest,
    actors: BTreeMap<u64, Actor>,
    sups: BTreeMap<NodeId, Sup>,
    builds: Vec<Build>,
    /// Members whose `init` returned, waiting for an answer.
    joining: BTreeSet<(NodeId, RoleIx)>,
    timers: BTreeSet<(NodeId, ArmingId)>,
    next: u64,
    left: Budget,
    raised: BTreeMap<FaultId, Raised>,
    /// Roles that read as gone, and which supervisors above were ending.
    /// That is final, except that the end of a supervisor whose own role
    /// returns brings all of its roles back.
    gone: BTreeMap<(NodeId, RoleIx, Vec<NodeId>), Option<[usize; 4]>>,
    built: BTreeMap<(NodeId, RoleIx), u64>,
    asked_roles: BTreeSet<(NodeId, RoleIx, Request)>,
    asked_nodes: BTreeSet<(NodeId, Request)>,
    /// Requests, by the path of their role, that wait for an incarnation.
    owed: BTreeSet<Vec<usize>>,
    /// Roles that failed or were asked to end and have not come back.
    failing: BTreeSet<(NodeId, RoleIx)>,
    /// The roles of nested supervisors that gave up, or were asked to end by
    /// their own handle.
    ended_nested: BTreeSet<(NodeId, RoleIx)>,
    /// Supervisors that gave up.
    gave_up: BTreeSet<NodeId>,
    /// The supervisor incarnations that a request was made for.
    asked_sups: BTreeSet<NodeId>,
    disturbed: bool,
    failed_program: bool,
    disarmed: BTreeSet<ArmingId>,
    now: u64,
}

const ROOT: NodeId = NodeId(0);

type Step = (String, bool, World);

/// Takes one step from a state: whether the program takes it by itself, its
/// name and what it does.
type Take<'a> = dyn FnMut(bool, String, &dyn Fn(&mut World)) + 'a;

fn ix(role: usize) -> RoleIx {
    RoleIx(role as u64)
}

fn role_index(role: RoleIx) -> usize {
    usize::try_from(role.0).expect("a small tree")
}

impl Case {
    fn shape_at(&self, path: &[usize]) -> &Shape {
        path.iter().fold(&self.shape, |shape, at| {
            shape.children[*at].nested.as_ref().unwrap()
        })
    }

    /// Every role a program can name at any time. A set's member has only its
    /// own handle.
    fn paths(&self) -> Vec<Vec<usize>> {
        fn below(shape: &Shape, path: &[usize], all: &mut Vec<Vec<usize>>) {
            for (at, child) in shape.children.iter().enumerate().filter(|c| !c.1.set) {
                let path = [path, &[at]].concat();
                if let Some(nested) = &child.nested {
                    below(nested, &path, all);
                }
                all.push(path);
            }
        }
        let mut all = Vec::new();
        below(&self.shape, &[], &mut all);
        all
    }

    fn child(&self, world: &World, node: NodeId, role: RoleIx) -> &Child {
        &self.shape_at(&world.sups[&node].path).children[role_index(role)]
    }
}

impl World {
    fn new(case: &Case) -> Self {
        let mut world = Self {
            forest: Forest::default(),
            actors: BTreeMap::new(),
            sups: BTreeMap::new(),
            builds: Vec::new(),
            joining: BTreeSet::new(),
            timers: BTreeSet::new(),
            next: 0,
            left: case.budget.clone(),
            raised: BTreeMap::new(),
            gone: BTreeMap::new(),
            built: BTreeMap::new(),
            asked_roles: BTreeSet::new(),
            asked_nodes: BTreeSet::new(),
            owed: BTreeSet::new(),
            failing: BTreeSet::new(),
            asked_sups: BTreeSet::new(),
            ended_nested: BTreeSet::new(),
            gave_up: BTreeSet::new(),
            disturbed: false,
            failed_program: false,
            disarmed: BTreeSet::new(),
            now: 0,
        };
        world.create(case, ROOT, None, Vec::new());
        world
    }

    fn id(&mut self) -> u64 {
        self.next += 1;
        self.next
    }

    fn create(
        &mut self,
        case: &Case,
        node: NodeId,
        parent: Option<(NodeId, RoleIx)>,
        path: Vec<usize>,
    ) {
        let shape = case.shape_at(&path).clone();
        self.sups.insert(
            node,
            Sup {
                path,
                parent,
                building: Some(0),
                failed: false,
                faulted: false,
                asked: None,
                told: None,
                reported: parent.is_none(),
            },
        );
        self.event(
            case,
            Event::Created {
                node,
                parent,
                strategy: shape.strategy,
                intensity: shape.intensity,
                window: 60,
            },
        );
        for (role, child) in shape.children.iter().enumerate() {
            if child.later {
                continue;
            }
            self.event(
                case,
                Event::Declared {
                    node,
                    role: ix(role),
                    declared: child.declared(ix(role)),
                },
            );
        }
    }

    fn path_of(&self, node: NodeId, role: RoleIx) -> Vec<(NodeId, RoleIx)> {
        std::iter::successors(Some((node, role)), |(node, _)| self.sups.get(node)?.parent).collect()
    }

    fn event(&mut self, case: &Case, event: Event) {
        let settled: Vec<_> = self
            .sups
            .iter()
            .filter(|(_, sup)| sup.parent.is_some())
            .map(|(node, sup)| (*node, sup.path.iter().copied().map(ix).collect()))
            .filter(|(node, path): &(NodeId, Vec<RoleIx>)| {
                let role = (ROOT, path.clone());
                self.forest.supervisor_at(&role) == Some(*node) && !self.forest.is_settling(&role)
            })
            .map(|(node, _)| node)
            .collect();
        let gone: Vec<_> = self
            .forest
            .nodes
            .iter()
            .flat_map(|(node, state)| state.roles.walk().map(|(role, _)| (*node, role)))
            .filter(|(node, role)| self.forest.own_ruling(*node, *role) == Ruling::Gone)
            .collect();
        let commands = self.forest.apply(event, self.now);
        for (id, fault) in self.forest.faults.walk() {
            let owner = fault
                .owner
                .and_then(|owner| self.forest.recoveries.get(owner));
            if owner.is_some_and(|restart| restart.taken.contains(&fault.role)) {
                if let Some(raised) = self.raised.get_mut(&id) {
                    raised.replaced = false;
                }
            }
        }
        // A supervisor that a restart takes leaves its requests to the next.
        let kept = gone.into_iter().filter(|(node, _)| {
            let parent = self.forest.nodes.get(node).and_then(|node| node.parent);
            let slot = parent.and_then(|(parent, role)| self.forest.role(parent, role));
            slot.is_none_or(|slot| matches!(slot.state, State::Up | State::Requested(_)))
        });
        let spent: BTreeSet<_> = commands
            .iter()
            .filter_map(|command| match command {
                Command::Spent { node, role } => Some((*node, *role)),
                _ => None,
            })
            .chain(kept)
            .collect();
        let escalated: BTreeSet<_> = commands
            .iter()
            .filter_map(|command| match command {
                Command::Escalated { node, .. } => Some(*node),
                _ => None,
            })
            .collect();
        for command in commands {
            if let Command::Exhausted { node, .. } = command {
                assert!(
                    self.sups[&node].parent.is_none() || escalated.contains(&node),
                    "gives up below another supervisor without telling it"
                );
            }
            if let Command::Escalated { node, .. } = command {
                assert!(
                    !settled.contains(&node),
                    "gives up with nothing below it to settle"
                );
            }
            self.command(case, &command);
        }
        self.check_requests(&spent);
        self.check_step();
    }

    /// Every request still to be delivered shows as waiting, until its role or
    /// one above is down: gone, or waiting out a delay. `spent` were gone before
    /// this event, or are since.
    fn check_requests(&mut self, spent: &BTreeSet<(NodeId, RoleIx)>) {
        for (node, below) in self.forest.waiting.keys().filter(|(_, at)| at.len() > 1) {
            let mut path = self.sups[node].path.clone();
            path.extend(below.iter().copied().map(role_index));
            assert!(
                self.owed.contains(&path),
                "a request waits that nobody made: {path:?}"
            );
        }
        for path in std::mem::take(&mut self.owed) {
            let roles: Vec<_> = path.iter().copied().map(ix).collect();
            if self.forest.holds_request_for(ROOT, &roles) {
                self.owed.insert(path);
                continue;
            }
            let (role, above) = roles.split_last().expect("a role has a path");
            let mut at = Some(ROOT);
            let mut down = false;
            for (done, hop) in roles.iter().enumerate() {
                let Some(node) = at else { break };
                let at_role = done == above.len();
                down |= self.forest.ruling(node, *hop) == Ruling::Gone
                    || self.forest.own_ruling(node, *hop) == Ruling::Gone
                    || spent.contains(&(node, *hop))
                    || at_role
                        && self.forest.own_ruling(node, *hop)
                            == Ruling::Returning { delayed: true };
                at = self.child_of(node, *hop);
            }
            assert!(down, "a request waits, but does not show: {path:?}");
            let owner = above
                .iter()
                .try_fold(ROOT, |node, hop| self.child_of(node, *hop));
            if let Some(node) = owner {
                self.asked_roles.insert((node, *role, Request::Stop));
                self.failing.insert((node, *role));
            }
        }
    }

    fn command(&mut self, case: &Case, command: &Command) {
        match *command {
            Command::EndActor {
                node,
                role,
                actor,
                request,
            } => {
                self.delivered(node, role, request);
                self.check_stop_order(case, node, role);
                if let Some(actor) = self.actors.get_mut(&actor) {
                    actor.asked = actor.asked.max(Some(request));
                }
            }
            Command::DiscardActor { actor, request } => {
                let node = self.actors.get(&actor).map(|actor| actor.node);
                let terminated = node.is_some_and(|node| self.is_terminated(node));
                assert_eq!(
                    request == Request::Terminate,
                    terminated || self.forest.cut,
                    "a replacement whose init returned ends without its stop hook, or runs \
                     one after a terminate"
                );
                if let Some(actor) = self.actors.get_mut(&actor) {
                    actor.asked = Some(request);
                }
            }
            Command::EndNode { node, request, .. } => {
                self.check_discard(node, request);
                if let Some((parent, role)) = self.sups.get(&node).and_then(|sup| sup.parent) {
                    if self.delivered(parent, role, request) {
                        self.asked_sups.insert(node);
                    }
                }
                if let Some(sup) = self.sups.get_mut(&node) {
                    sup.asked = sup.asked.max(Some(request));
                }
            }
            Command::Build {
                recovery,
                node,
                role,
            } => {
                assert!(
                    !self.occupied(node, role),
                    "a replacement starts while the last incarnation still ends"
                );
                assert!(
                    self.is_in_a_group(case, node, role),
                    "restarts a role that its strategy leaves alone"
                );
                let built = self.built.entry((node, role)).or_default();
                *built += 1;
                assert!(
                    self.now > 0 || *built <= case.shape_at(&self.sups[&node].path).intensity,
                    "more restarts than the intensity allows"
                );
                self.builds.push(Build {
                    recovery,
                    node,
                    role,
                    child: None,
                    cancelled: false,
                });
            }
            Command::CancelBuild { recovery, role, .. } => {
                for build in &mut self.builds {
                    build.cancelled |= (build.recovery, build.role) == (recovery, role);
                }
            }
            Command::Arm { node, arming, .. } => {
                self.timers.insert((node, arming));
            }
            Command::Disarm { arming } => {
                let known = self.timers.iter().any(|(_, at)| *at == arming);
                assert!(known, "disarms a delay that is not armed");
                self.disarmed.insert(arming);
            }
            Command::Settle { fault, outcome, .. } => self.settled(case, fault, outcome),
            Command::FailProgram => self.failed_program = true,
            Command::Escalated { node, answered } => {
                assert!(self.gave_up.insert(node), "gives up twice");
                if answered {
                    self.ended_nested.extend(self.sups[&node].parent);
                    self.failing.extend(self.sups[&node].parent);
                }
            }
            Command::Restarting { node, role } => self.check_restarting(node, role),
            Command::Declined { fault } => {
                assert!(
                    self.raised[&fault].when != When::Before,
                    "declines a crash that came before the stop"
                );
            }
            Command::Spent { .. } | Command::Exhausted { .. } => {}
        }
    }

    /// No restart is charged for a crash that came after a stop.
    fn check_restarting(&self, node: NodeId, role: RoleIx) {
        let open = self.raised.values();
        let mut open = open
            .filter(|raised| raised.outcome.is_none() && raised.path[0] == (node, role))
            .peekable();
        assert!(
            open.peek().is_none() || open.any(|raised| raised.when != When::Late),
            "restarts {role:?} for a crash that came after the stop"
        );
    }

    /// An incarnation of `role` is asked to end. True when a request had been
    /// waiting for it.
    fn delivered(&mut self, node: NodeId, role: RoleIx, request: Request) -> bool {
        let mut path = self.sups[&node].path.clone();
        path.push(role_index(role));
        let roles: Vec<_> = path.iter().copied().map(ix).collect();
        // One that ends for another reason, as with the supervisor above it,
        // leaves the request waiting.
        let by_request = self
            .forest
            .role(node, role)
            .is_some_and(|slot| matches!(slot.state, State::Requested(_)));
        // A later request can wait further up for the replacement of the
        // supervisor while this incarnation takes an earlier one.
        let waits = self.forest.holds_request_for(ROOT, &roles);
        let owed = (by_request || !waits && self.forest.outermost_ending(node).is_none())
            && self.owed.contains(&path);
        if owed {
            if !waits {
                self.owed.remove(&path);
            }
            self.asked_roles.insert((node, role, request));
            self.failing.insert((node, role));
        }
        owed
    }

    /// A supervisor that no role holds ends with its stop hooks, unless a
    /// terminate reached it. One whose construction failed also does: it asks
    /// for a terminate, but stops what it started gracefully.
    fn check_discard(&self, node: NodeId, request: Request) {
        let sup = &self.sups[&node];
        let Some((parent, role)) = sup.parent else {
            return;
        };
        let slot = self.forest.role(parent, role);
        let held = slot.is_some_and(|slot| slot.occupant == Some(Occupant::Supervisor(node)));
        assert!(
            held || request == Request::Stop
                || sup.failed
                || self.asked_nodes.contains(&(node, request))
                || self.is_terminated(parent)
                || self.forest.cut,
            "a rebuild nothing waits for ends without its stop hooks"
        );
    }

    /// Whether a terminate reached `node` or a supervisor above it.
    fn is_terminated(&self, node: NodeId) -> bool {
        std::iter::successors(Some(node), |at| Some(self.sups.get(at)?.parent?.0)).any(|at| {
            self.sups
                .get(&at)
                .is_some_and(|sup| sup.asked == Some(Request::Terminate))
        })
    }

    /// Whether the strategy restarts `role` for `failed`, a role that ended. A
    /// set's member is answered for alone (spec 5.3).
    fn follows(&self, case: &Case, node: NodeId, role: RoleIx, failed: RoleIx) -> bool {
        let set = case.child(self, node, failed).set;
        role == failed
            || !set
                && match case.shape_at(&self.sups[&node].path).strategy {
                    Strategy::OneForOne => false,
                    Strategy::OneForAll => true,
                    Strategy::RestForOne => role > failed,
                }
    }

    /// Whether some role that crashed or was asked to end takes `role` with it.
    fn is_in_a_group(&self, case: &Case, node: NodeId, role: RoleIx) -> bool {
        let crashed = self.raised.values().flat_map(|raised| &raised.path);
        let asked = self
            .asked_roles
            .iter()
            .map(|(node, role, _)| (*node, *role));
        crashed
            .copied()
            .chain(asked)
            .chain(self.ended_nested.iter().copied())
            .any(|(at, failed)| at == node && self.follows(case, node, role, failed))
    }

    /// A restart stops the roles it takes last started first, one at a time.
    fn check_stop_order(&self, case: &Case, node: NodeId, role: RoleIx) {
        let Some(active) = self.forest.active(node) else {
            return;
        };
        let taken = &self.forest.recoveries[&active].taken;
        let by_restart = self
            .forest
            .role(node, role)
            .is_some_and(|slot| slot.state == State::Taken);
        if by_restart && !self.is_ending(node) {
            let named = self
                .failing
                .iter()
                .any(|(at, failed)| *at == node && self.follows(case, node, role, *failed));
            assert!(named, "stops {role:?}, which no failed role takes with it");
            for later in taken.iter().filter(|later| **later > role) {
                assert!(
                    !self.occupied(node, *later),
                    "stops {role:?} before {later:?}"
                );
            }
        }
    }

    fn occupied(&self, node: NodeId, role: RoleIx) -> bool {
        self.actors
            .values()
            .any(|actor| (actor.node, actor.role) == (node, role) && actor.reported)
            || self
                .sups
                .values()
                .any(|sup| sup.parent == Some((node, role)) && sup.reported)
    }

    fn settled(&mut self, case: &Case, fault: FaultId, outcome: Outcome) {
        let raised = self.raised[&fault].clone();
        assert_eq!(raised.outcome, None, "one crash settled twice");
        let declared = raised.answer == Some(Answer::GiveUp)
            || raised.path.iter().any(|(node, role)| {
                self.sups.contains_key(node) && case.child(self, *node, *role).kind == Temporary
            });
        let (node, role) = raised.path[0];
        let stays_down = raised.answer == Some(Answer::GiveUp)
            || (raised.answer.is_some()
                && self.sups.contains_key(&node)
                && case.child(self, node, role).kind == Temporary);
        if stays_down && raised.answer != Some(Answer::Escalate) {
            assert_eq!(outcome, Outcome::Accepted, "a declared crash is accepted");
        }
        let ended = !self.sups.contains_key(&node)
            || self.is_ending(node)
            || self.left.cut != case.budget.cut
            || self.left.program_end != case.budget.program_end;
        if outcome == Outcome::Unrecovered && !ended {
            assert!(
                self.forest.own_ruling(node, role) == Ruling::Gone
                    || case.child(self, node, role).kind == Permanent,
                "a crash whose role returns counts as lost"
            );
            assert!(
                !raised.replaced,
                "a crash whose role was back counts as lost"
            );
        }
        match outcome {
            Outcome::Recovered => {
                assert!(
                    raised.answer != Some(Answer::Escalate)
                        || raised.when == When::Late
                        || self.forest.outermost_ending(node).is_some()
                        || !self.forest.nodes.contains_key(&node),
                    "an escalated crash was restarted by its own supervisor"
                );
                // A crash below a `temporary` supervisor that a group restart
                // stops settles with that restart (spec 5.5).
                assert!(
                    declared
                        || raised.path.iter().any(|(node, role)| {
                            self.built.contains_key(&(*node, *role))
                                && self.forest.role(*node, *role).is_some_and(|slot| {
                                    slot.occupant.is_some()
                                        || matches!(slot.state, State::Vacant | State::Gone)
                                })
                        }),
                    "recovered without a replacement"
                );
            }
            Outcome::Accepted => assert!(declared, "accepted, but no policy declared it"),
            Outcome::Unrecovered => {}
        }
        let disturbed = self.disturbed;
        // A stop ends a restart that waits out a delay.
        let asked = self.asked_nodes.len() + self.asked_roles.len() + self.owed.len() > 0;
        let cut_short = asked && has_delay(&case.shape);
        let raised = self.raised.get_mut(&fault).unwrap();
        raised.undisturbed &= !disturbed && !cut_short;
        raised.outcome = Some(outcome);
    }

    /// Whether `node` was asked to end, itself or with a supervisor above it.
    fn is_ending(&self, node: NodeId) -> bool {
        std::iter::successors(Some(node), |at| Some(self.sups.get(at)?.parent?.0))
            .any(|at| self.sups.get(&at).is_none_or(|sup| sup.asked.is_some()))
    }

    fn check_step(&mut self) {
        let forest = &self.forest;
        let answered = |raised: &&Raised| raised.when != When::Late;
        let answered = self.raised.values().filter(answered).count();
        let escalating = |raised: &&Raised| raised.answer == Some(Answer::Escalate);
        let hooks = self.raised.values().filter(escalating).count();
        let to_ask = self.left.role_requests.len() + self.left.node_requests.len();
        for (node, state) in &forest.nodes {
            let ending = forest
                .upward(*node)
                .filter(|at| {
                    let state = &forest.nodes[at];
                    state.end.is_some()
                        || state.parent.is_some_and(|(parent, role)| {
                            forest.holds(parent, role, Occupant::Supervisor(*at))
                                && (forest.is_leaving(parent, role)
                                    || forest.is_taken(parent, role))
                        })
                })
                .collect::<Vec<_>>();
            let mut members = BTreeMap::new();
            for (role, slot) in state.roles.walk() {
                if slot.declared.set && forest.own_ruling(*node, role) != Ruling::Gone {
                    *members.entry(slot.declared.declaration).or_insert(0) += 1;
                }
            }
            for (set, count) in members {
                // One whose supervisor still starts it has yet to join.
                assert!(state.starting || forest.member_count(*node, set) == count);
                let has = |count| forest.has_members(*node, set, count);
                let count = forest.member_count(*node, set);
                assert!(has(count) && !has(count + 1), "a set counts wrong");
            }
            for (role, _) in state.roles.walk() {
                let role = &role;
                let ruling = forest.ruling(*node, *role);
                // One that failed late can still come back, but only through
                // something new: a supervisor gives up, a crash hook escalates,
                // or another child fails or is asked to end, and the stop
                // doesn't cover it. A request brings nothing back where a stop
                // waits that covers the group.
                let late = forest
                    .path((*node, *role))
                    .any(|(at, role)| forest.is_late(at, role));
                let at = (*node, *role, ending.clone());
                let since = [self.gave_up.len(), hooks, answered, to_ask];
                if ruling == Ruling::Gone {
                    let before = late.then_some(since);
                    self.gone.insert(at, before);
                } else if let Some(before) = self.gone.remove(&at) {
                    assert!(
                        before.is_some_and(|before| {
                            let mut levels = forest.path((*node, *role));
                            let counts = if levels.all(|(at, _)| forest.holds_stop(at)) {
                                3
                            } else {
                                4
                            };
                            before[..counts] != since[..counts]
                        }),
                        "a role that was gone reads {ruling:?}"
                    );
                }
            }
        }
        check_abandoned(forest);
        for (node, _) in forest.nodes.iter().filter(|(_, state)| state.held) {
            let met = self.raised.values().any(|raised| {
                raised.outcome.is_none()
                    && raised.when != When::Late
                    && raised.path.iter().any(|(at, _)| at == node)
            });
            assert!(met, "a stop waits for no crash that it met");
        }
        for (node, state) in &forest.nodes {
            // A restart that takes a supervisor above answers for it as well.
            let replaced = |at: NodeId| {
                let parent = forest.nodes[&at].parent;
                parent.is_some_and(|(above, role)| forest.is_taken(above, role))
            };
            assert!(
                state.late.is_empty()
                    || forest.holds_stop(*node)
                    || forest
                        .upward(*node)
                        .any(|at| forest.is_orphaned(at) || replaced(at)),
                "a role stays down though no stop waits"
            );
        }
        for fault in forest.faults.walk().map(|(_, fault)| fault) {
            assert!(
                fault
                    .owner
                    .is_none_or(|owner| forest.recoveries.contains(owner)),
                "a crash waits for a restart that is over"
            );
        }
        self.check_work();
    }

    /// A child that is down and comes back is work, unless it is
    /// `#[background]`, and one that stays down is not (spec 5.9.1). An actor
    /// that still ends holds the program itself.
    fn check_work(&self) {
        let forest = &self.forest;
        // A cut ends every restart, and each role is gone once the last end
        // that could still bring it back has arrived.
        if forest.cut {
            return;
        }
        let owed = forest.foreground_returns(true);
        // A crash that a restart answers stands for all that the restart takes.
        let ordinary = |id| {
            let mut crashes = forest.faults.answered_by(id);
            crashes.any(|id| !forest.faults[&id].background)
        };
        let crashed = |node: NodeId, role: RoleIx| {
            let mut restarts = forest.recoveries.of(node, role);
            restarts.any(|(id, _)| ordinary(id))
        };
        // Without the delays, as after a shutdown request, every other restart
        // still holds the program for each ordinary child it has yet to bring
        // back, and no delay does.
        let without = forest.foreground_returns(false);
        let restarts = forest.recoveries.walk();
        let (delayed, active): (Vec<_>, Vec<_>) =
            restarts.partition(|(_, recovery)| matches!(recovery.phase, Phase::Delayed { .. }));
        for (id, recovery) in &active {
            let node = recovery.node;
            for role in recovery.failed.iter().chain(&recovery.taken) {
                let crash = forest
                    .recoveries
                    .of(node, *role)
                    .any(|(id, _)| active.iter().any(|(at, _)| *at == id) && ordinary(id));
                assert!(
                    recovery.back.contains(role)
                        || forest.is_background(node, *role)
                        || ordinary(*id)
                        || crash
                        || without.contains(&(node, *role)),
                    "{node:?} {role:?} is being restarted, but holds no program"
                );
            }
        }
        for (node, role) in &without {
            let mut restarts = forest.recoveries.of(*node, *role);
            assert!(
                restarts.any(|(id, _)| delayed.iter().all(|(at, _)| *at != id)),
                "{node:?} {role:?} holds the program only for a delay"
            );
        }
        for (node, state) in &forest.nodes {
            let held = forest.holds_stop(*node);
            for (role, slot) in state.roles.walk() {
                let down = slot.occupant.is_none() && !slot.declared.background;
                let returns = matches!(forest.own_ruling(*node, role), Ruling::Returning { .. });
                // The supervisor's own turn starts it for the first time.
                let first = state.starting && forest.recoveries.of(*node, role).next().is_none();
                // A stop is ahead of its restart. Only the crash of a
                // `#[background]` child, which is no work, could bring it back.
                // Once a restart is to replace a supervisor above, which ends the
                // stop, that restart stands for all below.
                let replaced = || {
                    let mut above = forest.path((*node, role)).skip(1);
                    above.any(|(at, role)| {
                        forest.recoveries.of(at, role).any(|(id, recovery)| {
                            !recovery.back.contains(&role)
                                && (owed.contains(&(at, role)) || ordinary(id))
                        })
                    })
                };
                let late = (held || replaced())
                    && (state.late.contains_key(&role)
                        || state.failing.get(&role).is_some_and(|failing| failing.late));
                assert!(
                    !down
                        || !returns
                        || first
                        || late
                        || owed.contains(&(*node, role))
                        || crashed(*node, role),
                    "{node:?} {role:?} is down and comes back, but holds no program"
                );
            }
        }
        for (node, role) in owed {
            let slot = forest.role(node, role);
            // A supervisor that is about to give up has yet to say so.
            let refused = forest.recoveries.first(node, Stage::Refused).is_some();
            assert!(
                refused
                    || slot.is_some_and(|slot| slot.occupant.is_some())
                    || forest.own_ruling(node, role) != Ruling::Gone,
                "{node:?} {role:?} holds the program, but stays down"
            );
        }
    }

    /// One crash, with nothing else going on, restarted every role that its
    /// supervisor's strategy names.
    fn check_group(&self, case: &Case) {
        let quiet = !self.disturbed
            && self.asked_roles.is_empty()
            && self.asked_nodes.is_empty()
            && self.left.joins == case.budget.joins;
        let (true, 1, Some(raised)) = (quiet, self.raised.len(), self.raised.values().next())
        else {
            return;
        };
        let (node, failed) = raised.path[0];
        if !raised.started
            || raised.outcome != Some(Outcome::Recovered)
            || self.gave_up.contains(&node)
        {
            return;
        }
        let Some(sup) = self.sups.get(&node) else {
            return;
        };
        for (at, child) in case.shape_at(&sup.path).children.iter().enumerate() {
            let named = child.kind != Temporary && !child.later;
            if named && self.follows(case, node, ix(at), failed) {
                assert!(
                    self.built.contains_key(&(node, ix(at))),
                    "a group restart left out {:?}",
                    ix(at)
                );
            }
        }
    }

    /// A role of a supervisor that lives on is gone only for a reason: its
    /// kind, a request, its crash hook, or the end of the program.
    fn check_gone(&self, case: &Case, node: NodeId, role: RoleIx) {
        let asked = || {
            let mut asked = self.asked_roles.iter();
            asked.any(|(at, of, _)| (*at, *of) == (node, role))
        };
        let gave_up = self
            .raised
            .values()
            .any(|raised| raised.path[0] == (node, role) && raised.answer == Some(Answer::GiveUp));
        let ended =
            self.left.program_end != case.budget.program_end || self.left.cut != case.budget.cut;
        let declined = match case.child(self, node, role).kind {
            Permanent => false,
            Transient => asked(),
            Temporary => true,
        };
        assert!(
            declined || gave_up || ended,
            "{node:?} {role:?} is gone for no reason"
        );
    }

    /// What must hold when nothing inside the program is left to happen.
    fn check_rest(&self, case: &Case) {
        let forest = &self.forest;
        for recovery in forest.recoveries.walk().map(|(_, recovery)| recovery) {
            assert!(
                matches!(recovery.phase, Phase::Delayed { .. }),
                "a restart never finishes: {recovery:?}"
            );
        }
        for (id, fault) in forest.faults.walk() {
            assert!(fault.owner.is_some(), "crash {id:?} is never settled");
        }
        for (node, state) in &forest.nodes {
            assert!(state.end.is_none(), "{node:?} never finishes ending");
            assert!(!state.held, "a stop of {node:?} waits for ever");
            for (role, _) in state.roles.walk() {
                let role = &role;
                let held = forest.waiting.contains_key(&(*node, vec![*role]));
                let waits = forest.requests_at(*node, *role).next().is_some();
                // One below a role that waits out its delay waits with it.
                let delayed = forest.ruling(*node, *role) == Ruling::Returning { delayed: true };
                assert!(!waits || delayed && !held, "a request waits for ever");
                match forest.ruling(*node, *role) {
                    Ruling::Returning { delayed } => {
                        assert!(delayed, "{node:?} {role:?} returns for ever");
                    }
                    Ruling::Live => assert!(self.occupied(*node, *role), "nothing holds a role"),
                    Ruling::Gone => {
                        assert!(
                            !self.occupied(*node, *role),
                            "a role that is gone still runs"
                        );
                        self.check_gone(case, *node, *role);
                    }
                }
            }
        }
        assert!(
            self.joining.is_empty(),
            "a member's start is never answered"
        );
        for (node, request) in &self.asked_nodes {
            let Some(sup) = self.sups.get(node) else {
                continue;
            };
            panic!("{node:?} {sup:?} outlives {request:?}");
        }
        for (node, role, request) in &self.asked_roles {
            if !self.sups.contains_key(node) {
                continue;
            }
            let child = case.child(self, *node, *role);
            let returns = child.kind == Permanent
                || (child.kind == Transient && !child.set && *request == Request::Terminate);
            let ruling = forest.ruling(*node, *role);
            if !returns {
                assert_eq!(ruling, Ruling::Gone, "{request:?} did not end the role");
            }
        }
        let alone = self.raised.is_empty()
            && self.asked_nodes.is_empty()
            && self.asked_roles.len() == 1
            && self.left.role_requests.len() + 1 == case.budget.role_requests.len()
            && self.left.node_requests == case.budget.node_requests
            && self.left.failures == case.budget.failures
            && self.left.program_end == case.budget.program_end
            && self.left.cut == case.budget.cut;
        for (node, role, request) in self.asked_roles.iter().filter(|_| alone) {
            if *request == Request::Terminate && self.sups.contains_key(node) {
                let child = case.child(self, *node, *role);
                if child.kind != Temporary && !child.set {
                    let ruling = forest.ruling(*node, *role);
                    assert_ne!(ruling, Ruling::Gone, "a terminated child did not return");
                }
            }
        }
        self.check_group(case);
        for raised in self.raised.values() {
            // Only a top-level supervisor that gives up leaves a crash
            // unanswered when nothing else interfered.
            if raised.undisturbed && raised.outcome == Some(Outcome::Unrecovered) {
                assert!(self.failed_program, "a crash was lost: {raised:?}");
            }
        }
    }

    /// The supervisor or restart that `node`'s finished construction reports
    /// to, and what it reports.
    fn finish_child(
        &mut self,
        case: &Case,
        node: NodeId,
        role: RoleIx,
        occupant: Option<Occupant>,
        faulted: bool,
    ) {
        // The construction this child belongs to.
        let running = self
            .builds
            .iter()
            .position(|build| (build.node, build.role) == (node, role));
        if let Some(at) = running {
            let recovery = self.builds.remove(at).recovery;
            let built = match occupant {
                Some(occupant) => {
                    let crashed = match occupant {
                        Occupant::Actor(id) => self.actors[&id].crashed.is_some(),
                        Occupant::Supervisor(child) => self.gave_up.contains(&child),
                    };
                    if !crashed {
                        self.failing.remove(&(node, role));
                        for raised in self.raised.values_mut() {
                            if raised.path[0] == (node, role) {
                                raised.replaced = true;
                            }
                        }
                    }
                    Built::Up(occupant)
                }
                None if faulted => Built::Faulted(Some(self.raise(node, role, true))),
                None => Built::Nothing,
            };
            self.event(
                case,
                Event::Built {
                    recovery,
                    node,
                    role,
                    built,
                },
            );
            return;
        }
        let Some(occupant) = occupant else {
            // A first construction fails as a whole.
            self.sups.get_mut(&node).unwrap().faulted |= faulted;
            self.fail_construction(case, node);
            return;
        };
        self.event(
            case,
            Event::Installed {
                node,
                role,
                occupant,
            },
        );
        let next = self.sups[&node].building.map(|at| at + 1);
        self.sups.get_mut(&node).unwrap().building = next;
    }

    /// Open the record of a crash of `role`, in its `init` or later.
    fn raise(&mut self, node: NodeId, role: RoleIx, in_init: bool) -> FaultId {
        let fault = FaultId(NonZeroU64::new(self.id()).unwrap());
        let raised = Raised {
            path: self.path_of(node, role),
            // No hook answers for a fault in `init`.
            answer: in_init.then_some(Answer::Restart),
            undisturbed: !self.disturbed
                && self.asked_nodes.is_empty()
                && self.asked_roles.is_empty()
                && self.owed.is_empty(),
            started: self.sups[&node].building.is_none(),
            when: if in_init {
                When::Init
            } else if self.forest.holds_stop(node) {
                When::Late
            } else {
                When::Before
            },
            replaced: false,
            outcome: None,
        };
        self.raised.insert(fault, raised);
        self.failing.insert((node, role));
        fault
    }

    fn fail_construction(&mut self, case: &Case, node: NodeId) {
        let sup = self.sups.get_mut(&node).unwrap();
        sup.building = None;
        sup.failed = true;
        self.disturbed |= sup.parent.is_none();
        self.event(
            case,
            Event::RequestNode {
                node,
                request: Request::Terminate,
            },
        );
    }

    fn report(&mut self, actor: Option<u64>, node: Option<NodeId>) {
        if let Some(actor) = actor.and_then(|actor| self.actors.get_mut(&actor)) {
            actor.reported = true;
        }
        if let Some(sup) = node.and_then(|node| self.sups.get_mut(&node)) {
            sup.reported = true;
        }
    }

    fn steps(&self, case: &Case) -> Vec<Step> {
        let mut steps = Vec::new();
        let mut step = |inside: bool, name: String, change: &dyn Fn(&mut Self)| {
            LAST.with_borrow_mut(|last| last.clone_from(&name));
            let mut next = self.clone();
            change(&mut next);
            steps.push((name, inside, next));
        };
        self.actor_steps(case, &mut step);
        self.supervisor_steps(case, &mut step);
        for build in &self.builds {
            if build
                .child
                .is_some_and(|child| self.sups.contains_key(&child))
            {
                continue;
            }
            self.start_child(
                case,
                &mut step,
                build.node,
                build.role,
                Some(build.recovery),
            );
        }
        for (node, arming) in &self.timers {
            step(false, format!("{arming:?} elapses"), &|w| {
                w.timers.remove(&(*node, *arming));
                let before = w.disarmed.contains(arming).then(|| w.forest.clone());
                w.event(
                    case,
                    Event::DelayElapsed {
                        node: *node,
                        arming: *arming,
                    },
                );
                assert!(
                    before.is_none_or(|before| before == w.forest),
                    "a disarmed delay still acts"
                );
            });
        }
        self.requests(case, &mut step);
        self.member_steps(case, &mut step);
        steps
    }

    /// A program starts a member, and the member asks to join its set. The
    /// `init` of a child can start one while its supervisor is constructed.
    fn member_steps(&self, case: &Case, step: &mut Take<'_>) {
        for (node, sup) in self.sups.iter().filter(|_| self.left.joins > 0) {
            for (at, child) in case.shape_at(&sup.path).children.iter().enumerate() {
                let seat = (*node, ix(at));
                if child.later
                    && !self.joining.contains(&seat)
                    && self.forest.role(*node, seat.1).is_none()
                {
                    step(false, format!("a member is built for {seat:?}"), &|w| {
                        w.left.joins -= 1;
                        w.joining.insert(seat);
                    });
                }
            }
        }
        for seat in &self.joining {
            let (node, role) = *seat;
            let declared = self
                .sups
                .get(&node)
                .map(|sup| case.shape_at(&sup.path).children[role_index(role)].declared(role));
            // A supervisor that has ended answers without looking further.
            let declared = declared.unwrap_or_else(|| actor(Temporary).declared(role));
            let mut asked = self.clone();
            let id = asked.id();
            let answer = asked.forest.admit(node, role, declared, id, self.now);
            if answer == Admission::Wait {
                assert_eq!(asked.forest, self.forest, "a start that waits acts");
                // The restart it waits for may itself wait on the start.
                let above = self.path_of(node, role);
                assert!(
                    !above.iter().any(|(at, _)| self.asked_sups.contains(at)),
                    "a start waits behind a stop"
                );
                continue;
            }
            step(
                true,
                format!("the member of {seat:?} is {answer:?}"),
                &|w| {
                    w.joining.remove(seat);
                    w.forest = asked.forest.clone();
                    w.next = asked.next;
                    let stopped = w
                        .path_of(node, role)
                        .iter()
                        .any(|(at, _)| w.asked_sups.contains(at));
                    if answer == Admission::Joined {
                        assert!(!w.is_ending(node), "a member joins after the end began");
                        assert!(!stopped, "a member joins after a stop");
                        assert!(
                            w.sups[&node].building.is_none()
                                && w.builds
                                    .iter()
                                    .all(|build| build.cancelled || build.node != node),
                            "a member joins during a construction"
                        );
                        let member = Actor {
                            node,
                            role,
                            asked: None,
                            crashed: None,
                            reported: true,
                        };
                        w.actors.insert(id, member);
                    } else {
                        // A request that a role above has yet to carry out
                        // passes to the supervisor that returns to it.
                        let held = w.path_of(node, role).iter().skip(1).any(|(at, role)| {
                            w.asked_roles.iter().any(|a| (a.0, a.1) == (*at, *role))
                                || (!w.asked_nodes.is_empty()
                                    && w.ended_nested.contains(&(*at, *role)))
                        });
                        let owed = w.sups.get(&node).is_some_and(|sup| {
                            w.owed.iter().any(|path| sup.path.starts_with(path))
                        });
                        // A cut restart leaves its construction to nobody.
                        let orphaned = w
                            .path_of(node, role)
                            .iter()
                            .skip(1)
                            .any(|(at, role)| w.forest.own_ruling(*at, *role) == Ruling::Gone);
                        assert!(
                            stopped || held || owed || w.is_ending(node) || orphaned,
                            "a member is refused, but nothing stops"
                        );
                    }
                    w.check_step();
                },
            );
        }
    }

    /// Actor `id` is asked to end by its own handle or its own code.
    fn own_end_steps(&self, case: &Case, step: &mut Take<'_>, id: u64, state: &Actor) {
        let (node, role, occupant) = (state.node, state.role, Occupant::Actor(id));
        for (at, request) in self.left.role_requests.iter().enumerate() {
            let request = *request;
            step(
                false,
                format!("actor {id} ends itself, {request:?}"),
                &|w| {
                    w.left.role_requests.remove(at);
                    w.disturbed |= request == Request::Terminate;
                    w.asked_roles.insert((node, role, request));
                    w.failing.insert((node, role));
                    w.actors.get_mut(&id).unwrap().asked = Some(request);
                    w.event(
                        case,
                        Event::EndBegun {
                            node,
                            role,
                            occupant,
                            request,
                        },
                    );
                },
            );
        }
    }

    fn actor_steps(&self, case: &Case, step: &mut Take<'_>) {
        for (id, state) in &self.actors {
            let (id, node, role) = (*id, state.node, state.role);
            let occupant = Occupant::Actor(id);
            if let Some(fault) = state.crashed {
                if !state.reported {
                    continue;
                }
                for answer in &case.answers {
                    step(true, format!("actor {id} ends, {answer:?}"), &|w| {
                        w.actors.remove(&id);
                        w.raised.get_mut(&fault).unwrap().answer = Some(*answer);
                        w.event(
                            case,
                            Event::Ended {
                                node,
                                role,
                                occupant,
                                fault: Some(fault),
                                answer: *answer,
                            },
                        );
                    });
                }
                continue;
            }
            let ending = state.asked.is_some() || self.is_ending(node);
            if ending && state.reported {
                step(true, format!("actor {id} ends"), &|w| {
                    w.actors.remove(&id);
                    w.event(
                        case,
                        Event::Ended {
                            node,
                            role,
                            occupant,
                            fault: None,
                            answer: Answer::Restart,
                        },
                    );
                });
            }
            if !ending && state.reported {
                self.own_end_steps(case, step, id, state);
            }
            if self.left.crashes > 0 {
                step(false, format!("actor {id} crashes"), &|w| {
                    w.left.crashes -= 1;
                    let fault = w.raise(node, role, false);
                    w.actors.get_mut(&id).unwrap().crashed = Some(fault);
                    w.event(
                        case,
                        Event::Crashed {
                            node,
                            role,
                            occupant,
                            fault: Some(fault),
                        },
                    );
                });
            }
        }
    }

    fn supervisor_steps(&self, case: &Case, step: &mut Take<'_>) {
        for (node, sup) in &self.sups {
            let node = *node;
            let below = self
                .sups
                .values()
                .any(|s| s.parent.is_some_and(|p| p.0 == node));
            let busy = below
                || self.actors.values().any(|actor| actor.node == node)
                || self.builds.iter().any(|build| build.node == node);
            if let Some(at) = sup.building {
                if below && self.sups.values().any(|s| s.parent == Some((node, ix(at)))) {
                    continue;
                }
                let unreported = self
                    .actors
                    .values()
                    .any(|actor| actor.node == node && !actor.reported);
                if self.is_ending(node) && !unreported {
                    step(true, format!("{node:?} abandons its construction"), &|w| {
                        w.fail_construction(case, node);
                    });
                    continue;
                }
                let shape = case.shape_at(&sup.path);
                if at < shape.children.iter().filter(|child| !child.later).count() {
                    self.start_child(case, step, node, ix(at), None);
                } else {
                    let background_sets = (shape.children.iter())
                        .all(|child| child.background || !(child.set || child.later));
                    step(true, format!("{node:?} is constructed"), &|w| {
                        w.sups.get_mut(&node).unwrap().building = None;
                        w.event(
                            case,
                            Event::Started {
                                node,
                                background_sets,
                            },
                        );
                    });
                }
                continue;
            }
            let told = sup
                .parent
                .and_then(|(parent, _)| self.sups.get(&parent)?.asked);
            if sup.reported && told > sup.told {
                step(true, format!("{node:?} is told to end"), &|w| {
                    w.sups.get_mut(&node).unwrap().told = told;
                    let request = told.expect("its supervisor was asked");
                    w.event(case, Event::RequestNode { node, request });
                });
            }
            if !sup.reported && !sup.failed {
                // Its parent hears of it only now; until then its end waits.
                step(true, format!("{node:?} is reported"), &|w| {
                    let (parent, role) = w.sups[&node].parent.expect("a root is reported");
                    w.report(None, Some(node));
                    let occupant = Some(Occupant::Supervisor(node));
                    w.finish_child(case, parent, role, occupant, false);
                });
            } else if self.is_ending(node) && !busy {
                step(true, format!("{node:?} ends"), &|w| {
                    let sup = w.sups.remove(&node).unwrap();
                    let Some((parent, role)) = sup.parent else {
                        w.event(case, Event::Released { node });
                        return;
                    };
                    w.event(
                        case,
                        Event::Ended {
                            node: parent,
                            role,
                            occupant: Occupant::Supervisor(node),
                            fault: None,
                            answer: Answer::Restart,
                        },
                    );
                    if !sup.reported {
                        w.finish_child(case, parent, role, None, sup.faulted);
                    }
                });
            }
        }
    }

    /// Start the child in `role`, for a first construction or a restart.
    fn start_child(
        &self,
        case: &Case,
        step: &mut Take<'_>,
        node: NodeId,
        role: RoleIx,
        restart: Option<RecoveryId>,
    ) {
        if case.child(self, node, role).nested.is_some() {
            step(
                true,
                format!("{node:?} {role:?} starts a supervisor"),
                &|w| {
                    let child = NodeId(w.id());
                    let mut path = w.sups[&node].path.clone();
                    path.push(role_index(role));
                    if let Some(build) = w
                        .builds
                        .iter_mut()
                        .find(|build| (build.node, build.role) == (node, role))
                    {
                        build.child = Some(child);
                    }
                    w.create(case, child, Some((node, role)), path);
                },
            );
            return;
        }
        // Actors that run before their supervisor hears of them.
        let early = self
            .actors
            .iter()
            .find(|(_, a)| (a.node, a.role) == (node, role) && !a.reported)
            .map(|(id, _)| *id);
        if let Some(id) = early {
            step(true, format!("actor {id} is reported"), &|w| {
                w.report(Some(id), None);
                w.finish_child(case, node, role, Some(Occupant::Actor(id)), false);
            });
            return;
        }
        step(true, format!("{node:?} {role:?} starts an actor"), &|w| {
            let id = w.id();
            w.actors.insert(
                id,
                Actor {
                    node,
                    role,
                    asked: None,
                    crashed: None,
                    reported: false,
                },
            );
        });
        let rebuild = restart.is_some()
            || self
                .path_of(node, role)
                .iter()
                .any(|at| self.builds.iter().any(|b| (b.node, b.role) == *at));
        if rebuild && self.left.failures > 0 {
            step(false, format!("{node:?} {role:?} fails in init"), &|w| {
                w.left.failures -= 1;
                w.finish_child(case, node, role, None, true);
            });
        }
    }

    /// A program can name a supervisor once its construction returned and its
    /// parent took it in.
    fn started(&self, node: NodeId) -> bool {
        std::iter::successors(Some(node), |at| Some(self.sups.get(at)?.parent?.0)).all(|at| {
            self.sups
                .get(&at)
                .is_some_and(|s| s.building.is_none() && s.reported)
        })
    }

    fn child_of(&self, node: NodeId, role: RoleIx) -> Option<NodeId> {
        let of = |sup: &(&NodeId, &Sup)| sup.1.parent == Some((node, role));
        self.sups.iter().find(of).map(|(id, _)| *id)
    }

    /// The program asks for the end of the role at `path`, whichever
    /// incarnation of its supervisors stands now.
    fn request_role(&mut self, case: &Case, from: NodeId, path: &[usize], request: Request) {
        let (last, above) = path.split_last().expect("a role has a path");
        let mut node = from;
        // What the first supervisor on the way that is not up answers with.
        let mut missing = None;
        let mut path_done = 0;
        for hop in above {
            let up = self.child_of(node, ix(*hop));
            match (self.forest.ruling(node, ix(*hop)), up) {
                (Ruling::Live, Some(child)) => {
                    node = child;
                    path_done += 1;
                }
                (ruling, _) => {
                    missing = Some(ruling);
                    break;
                }
            }
        }
        let role = ix(*last);
        let roles: Vec<_> = path.iter().copied().map(ix).collect();
        let event = Event::RequestRole {
            node: from,
            path: roles.clone(),
            request,
        };
        if let Some(ruling) = missing {
            // A role that is gone, or that waits out its own delay in a
            // replacement under construction, is down already.
            let mut at = Some(node);
            let mut down = false;
            for (done, hop) in path.iter().enumerate().skip(path_done) {
                let Some(on) = at.filter(|at| !self.forest.is_ending(*at)) else {
                    break;
                };
                let own = self.forest.own_ruling(on, ix(*hop));
                // What stands below one that is being replaced decides nothing.
                let replaced = self.forest.is_taken(on, ix(*hop));
                at = self.child_of(on, ix(*hop)).filter(|child| {
                    !replaced
                        || !self
                            .forest
                            .holds(on, ix(*hop), Occupant::Supervisor(*child))
                });
                let ends = done == above.len() && own == Ruling::Returning { delayed: true };
                if ends {
                    self.asked_roles.insert((on, ix(*hop), request));
                }
                down |= ends || own == Ruling::Gone;
            }
            let returns = matches!(ruling, Ruling::Returning { .. }) && !down;
            if returns {
                self.owed.insert(path.to_vec());
            }
            self.event(case, event);
            assert!(
                !returns
                    || !self.owed.contains(path)
                    || self.forest.holds_request_for(ROOT, &roles),
                "a request below a supervisor that returns is lost"
            );
            return;
        }
        self.asked_roles.insert((node, role, request));
        self.failing.insert((node, role));
        let of = |s: &(&NodeId, &Sup)| s.1.parent == Some((node, role));
        let held: Vec<_> = self.sups.iter().filter(of).map(|(id, _)| *id).collect();
        if self.forest.ruling(node, role) != Ruling::Gone {
            self.asked_sups.extend(held);
        }
        let cut = request == Request::Terminate
            && !self.is_ending(node)
            && self.forest.ruling(node, role) == Ruling::Live;
        self.event(case, event);
        if self.forest.holds_request_for(from, &roles) {
            let mut path = path.to_vec();
            path.splice(0..0, self.sups[&from].path.iter().copied());
            self.owed.insert(path);
        }
        let actors = self.actors.values();
        let asked = actors
            .filter(|a| (a.node, a.role) == (node, role) && a.crashed.is_none())
            .map(|a| a.asked)
            .chain(
                self.sups
                    .values()
                    .filter(|s| s.parent == Some((node, role)))
                    .map(|s| s.asked),
            )
            .next();
        assert!(
            !cut || asked.is_none_or(|asked| asked == Some(request)),
            "a terminate did not reach the role"
        );
    }

    fn requests(&self, case: &Case, step: &mut Take<'_>) {
        for (at, request) in self.left.role_requests.iter().enumerate() {
            if !self.started(ROOT) {
                break;
            }
            let declared = case.paths().into_iter().map(|path| (ROOT, path));
            // A member is named by the supervisor that started it.
            let members = self.forest.nodes.iter().flat_map(|(node, state)| {
                let shape = case.shape_at(&self.sups[node].path);
                let roles = state.roles.walk().map(|(role, _)| role_index(role));
                roles
                    .filter(|role| shape.children[*role].set)
                    .map(|role| (*node, vec![role]))
                    .collect::<Vec<_>>()
            });
            for (from, path) in declared.chain(members) {
                let request = *request;
                step(false, format!("{request:?} {from:?} {path:?}"), &|w| {
                    w.left.role_requests.remove(at);
                    w.disturbed |= request == Request::Terminate;
                    w.request_role(case, from, &path, request);
                });
            }
        }
        for (at, request) in self.left.node_requests.iter().enumerate() {
            for node in self.sups.keys().filter(|node| self.started(**node)) {
                let (node, request) = (*node, *request);
                step(false, format!("{request:?} {node:?}"), &|w| {
                    w.left.node_requests.remove(at);
                    w.disturbed |= request == Request::Terminate;
                    let path = w.sups[&node].path.clone();
                    if !path.is_empty() {
                        // A nested supervisor is asked through its role.
                        w.request_role(case, ROOT, &path, request);
                        return;
                    }
                    w.asked_nodes.insert((node, request));
                    w.asked_sups.insert(node);
                    w.event(case, Event::RequestNode { node, request });
                    if request == Request::Terminate {
                        assert_eq!(
                            w.sups.get(&node).map(|sup| sup.asked),
                            Some(Some(Request::Terminate)),
                            "a terminate did not reach the supervisor"
                        );
                    }
                });
            }
        }
        if self.left.program_end {
            step(false, "the program's end arrives".into(), &|w| {
                w.left.program_end = false;
                w.disturbed = true;
                w.event(case, Event::ProgramEnd);
                assert!(
                    w.forest.nodes.values().all(|node| !node.held),
                    "a stop waits on after the program's end"
                );
            });
        }
        if self.left.windows > 0 {
            step(false, "the restart window passes".into(), &|w| {
                w.left.windows -= 1;
                w.now += 100;
            });
        }
        if self.left.cut {
            step(false, "the program is cut".into(), &|w| {
                w.left.cut = false;
                w.disturbed = true;
                // What waits for a crash to be ruled on is cancelled after the
                // cut (spec 5.9.5), so the cut must not let it go on first.
                let unruled = |w: &World| -> Vec<_> {
                    let nodes = w.forest.nodes.iter();
                    nodes
                        .flat_map(|(node, state)| state.roles.walk().map(|at| (*node, at.0)))
                        .filter(|(node, role)| w.forest.faults.waits_for_ruling(*node, *role))
                        .map(|(node, role)| (node, role, w.forest.own_ruling(node, role)))
                        .collect()
                };
                let idle = w.forest.recoveries.walk().next().is_none();
                let before = unruled(w);
                w.event(case, Event::Cut);
                assert!(
                    !idle || before == unruled(w),
                    "a crash is ruled on by the cut, not by its answer"
                );
                assert!(
                    w.forest.recoveries.walk().next().is_none(),
                    "a restart outlives the cut"
                );
            });
        }
    }
}

thread_local! {
    /// The step being taken, for the report of one that fails a check.
    static LAST: std::cell::RefCell<String> = const { std::cell::RefCell::new(String::new()) };
}

struct Trace {
    step: String,
    before: Option<Rc<Trace>>,
}

fn key(world: &World) -> u64 {
    let mut hasher = FxHasher::default();
    world.hash(&mut hasher);
    hasher.finish()
}

/// Visit every state the case can reach from `start`. A failed check reports the
/// shortest ordering that leads to it.
fn explore(case: &Case, start: World) {
    let mut seen = HashSet::new();
    let mut frontier = vec![(start, None::<Rc<Trace>>)];
    while !frontier.is_empty() {
        let mut next = Vec::new();
        for (world, trace) in frontier {
            let checked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let steps = world.steps(case);
                if !steps.iter().any(|(_, inside, _)| *inside) {
                    world.check_rest(case);
                }
                steps
            }));
            let Ok(steps) = checked else {
                let mut names = vec![LAST.with_borrow(Clone::clone)];
                let mut at = &trace;
                while let Some(trace) = at {
                    names.push(trace.step.clone());
                    at = &trace.before;
                }
                names.reverse();
                panic!(
                    "{}, after:\n  {}\n{:#?}",
                    case.name,
                    names.join("\n  "),
                    world.forest
                );
            };
            for (step, _, state) in steps {
                if seen.insert(key(&state)) {
                    let before = trace.clone();
                    next.push((state, Some(Rc::new(Trace { step, before }))));
                }
            }
        }
        frontier = next;
    }
}

const STRATEGIES: [Strategy; 3] = [
    Strategy::OneForOne,
    Strategy::OneForAll,
    Strategy::RestForOne,
];
const KINDS: [Kind; 3] = [Permanent, Transient, Temporary];

/// Explore every shape under every budget, one case to a thread at a time.
fn run(shapes: &[(String, Shape)], budgets: &[Budget], answers: &[Answer]) {
    let cases: Vec<_> = shapes
        .iter()
        .flat_map(|(name, shape)| {
            budgets.iter().map(move |budget| Case {
                name: format!("{name} with {budget:?}"),
                shape: shape.clone(),
                budget: budget.clone(),
                answers: answers.to_vec(),
            })
        })
        .collect();
    let next = AtomicUsize::new(0);
    let threads = std::thread::available_parallelism().map_or(1, |cores| cores.get().min(4));
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                while let Some(case) = cases.get(next.fetch_add(1, Ordering::Relaxed)) {
                    explore(case, World::new(case));
                }
            });
        }
    });
}

fn flat_trees() -> Vec<(String, Shape)> {
    let mut shapes = Vec::new();
    for strategy in STRATEGIES {
        for a in KINDS {
            for b in KINDS {
                for how in ["plain", "delayed", "member"] {
                    let first = match how {
                        "plain" => actor(a),
                        "delayed" => delayed(actor(a)),
                        _ => member(actor(a)),
                    };
                    shapes.push((
                        format!("{strategy:?} [{a:?} {how}, {b:?}]"),
                        tree(strategy, 1, vec![first, actor(b)]),
                    ));
                }
            }
        }
    }
    shapes
}

fn nested_trees() -> Vec<(String, Shape)> {
    let mut shapes = Vec::new();
    for outer in STRATEGIES {
        for kind in KINDS {
            for (how, leaf) in [
                ("plain", actor(Permanent)),
                ("delayed", delayed(actor(Permanent))),
                ("member", member(actor(Transient))),
            ] {
                for inner in 0..2 {
                    shapes.push((
                        format!("{outer:?} [{kind:?} nested({inner}) [{how}], permanent]"),
                        tree(
                            outer,
                            1,
                            vec![
                                nested(kind, tree(Strategy::OneForOne, inner, vec![leaf.clone()])),
                                actor(Permanent),
                            ],
                        ),
                    ));
                }
            }
        }
    }
    shapes
}

/// Three levels, with the crash at the bottom.
fn deep_trees() -> Vec<(String, Shape)> {
    let mut shapes = Vec::new();
    for top in KINDS {
        for middle in KINDS {
            for (how, leaf) in [
                ("plain", actor(Permanent)),
                ("delayed", delayed(actor(Permanent))),
            ] {
                for intensity in 0..2 {
                    let bottom = tree(Strategy::OneForOne, intensity, vec![leaf.clone()]);
                    let inner = tree(Strategy::OneForOne, 1, vec![nested(middle, bottom)]);
                    shapes.push((
                        format!("[{top:?} [{middle:?} ({intensity}) [{how}]]]"),
                        tree(Strategy::OneForOne, 1, vec![nested(top, inner)]),
                    ));
                }
            }
        }
    }
    shapes
}

/// Groups of three, and a group below a group.
fn group_trees() -> Vec<(String, Shape)> {
    let mut shapes = Vec::new();
    for strategy in [Strategy::OneForAll, Strategy::RestForOne] {
        for kind in KINDS {
            for how in ["plain", "delayed", "member"] {
                let middle = match how {
                    "plain" => actor(kind),
                    "delayed" => delayed(actor(kind)),
                    _ => member(actor(kind)),
                };
                shapes.push((
                    format!("{strategy:?} [permanent, {kind:?} {how}, permanent]"),
                    tree(
                        strategy,
                        2,
                        vec![actor(Permanent), middle, actor(Permanent)],
                    ),
                ));
            }
            let pair = tree(strategy, 1, vec![actor(Permanent), actor(Transient)]);
            shapes.push((
                format!("{strategy:?} [{kind:?} group, permanent]"),
                tree(strategy, 1, vec![nested(kind, pair)]),
            ));
        }
    }
    shapes
}

/// A set that is empty until the program starts a member.
fn growing_trees() -> Vec<(String, Shape)> {
    let mut shapes = Vec::new();
    for strategy in STRATEGIES {
        for kind in KINDS {
            for (how, sibling) in [
                ("plain", actor(Permanent)),
                ("delayed", delayed(actor(Permanent))),
            ] {
                let set = tree(strategy, 1, vec![sibling, later(actor(kind))]);
                shapes.push((
                    format!("{strategy:?} [permanent {how}, {kind:?} started later]"),
                    set.clone(),
                ));
                shapes.push((
                    format!("[{strategy:?} [permanent {how}, {kind:?} started later]]"),
                    tree(Strategy::OneForOne, 1, vec![nested(Permanent, set)]),
                ));
            }
        }
    }
    shapes
}

/// What may happen in one exploration. It covers every part of its budget as
/// well, because nothing in a budget has to happen.
fn budgets() -> Vec<Budget> {
    let crash = Budget {
        crashes: 1,
        ..Budget::default()
    };
    let mut all = vec![
        Budget {
            crashes: 2,
            windows: 1,
            ..Budget::default()
        },
        Budget {
            failures: 1,
            ..crash.clone()
        },
        Budget {
            program_end: true,
            node_requests: vec![Request::Stop],
            ..crash.clone()
        },
        Budget {
            cut: true,
            ..crash.clone()
        },
        Budget {
            node_requests: vec![Request::Stop, Request::Terminate],
            ..crash.clone()
        },
    ];
    all.push(Budget {
        role_requests: vec![Request::Stop, Request::Terminate],
        ..crash.clone()
    });
    for request in [Request::Stop, Request::Terminate] {
        all.push(Budget {
            role_requests: vec![request],
            node_requests: vec![Request::Stop],
            ..crash.clone()
        });
    }
    all
}

#[test]
fn every_ordering_of_one_supervisor() {
    run(&flat_trees(), &budgets(), &[Answer::Restart]);
}

/// A restart counts for as long as the window, its last instant included
/// (spec 5.4).
#[test]
fn a_restart_counts_until_its_window_has_passed() {
    let counts: [(u64, &[u64], bool); 4] = [
        (1, &[0, 60], true),
        (1, &[0, 61], false),
        (2, &[0, 60, 60], true),
        (2, &[0, 60, 61], false),
    ];
    for (intensity, crashes, gives_up) in counts {
        let case = Case {
            name: format!("{intensity} restarts, crashes at {crashes:?}"),
            shape: tree(Strategy::OneForOne, intensity, vec![actor(Permanent)]),
            budget: Budget {
                crashes: u32::try_from(crashes.len()).expect("a few crashes"),
                ..Budget::default()
            },
            answers: vec![Answer::Restart],
        };
        let mut world = World::new(&case);
        for at in crashes {
            world = settled(&case, world);
            world.now = *at;
            world = world
                .steps(&case)
                .into_iter()
                .find(|(_, _, next)| next.left.crashes < world.left.crashes)
                .expect("the child is up")
                .2;
        }
        assert_eq!(
            settled(&case, world).failed_program,
            gives_up,
            "{}",
            case.name
        );
    }
}

/// A restart counts against a failure only when one window holds both. A slow
/// crash hook can answer for a failure after a later one was restarted.
#[test]
fn a_later_restart_counts_only_within_the_window() {
    for (later_crash, gives_up) in [(60, true), (61, false)] {
        let case = Case {
            name: format!("a later crash at {later_crash}"),
            shape: tree(
                Strategy::OneForOne,
                1,
                vec![actor(Permanent), actor(Permanent)],
            ),
            budget: Budget {
                crashes: 2,
                ..Budget::default()
            },
            answers: vec![Answer::Restart],
        };
        let mut world = settled(&case, World::new(&case));
        let take = |world: World, name: &str| {
            let step = world.steps(&case).into_iter().find(|step| step.0 == name);
            step.unwrap_or_else(|| panic!("no step {name:?}")).2
        };
        let ids: Vec<_> = world.actors.keys().copied().collect();
        world = take(world, &format!("actor {} crashes", ids[0]));
        world.now = later_crash;
        world = take(world, &format!("actor {} crashes", ids[1]));
        world = take(world, &format!("actor {} ends, Restart", ids[1]));
        for _ in 0..2 {
            // The second child is built and reported before the first one ends.
            let next = world
                .steps(&case)
                .into_iter()
                .find(|step| step.1 && !step.0.contains(" ends"));
            world = next.expect("the second child is rebuilt").2;
        }
        let end = settled(&case, world);
        assert_eq!(end.failed_program, gives_up, "{}", case.name);
    }
}

/// The delay of a `transient` child applies after `terminate` too (spec 5.4);
/// a request that a `permanent` child returns from takes effect at once.
#[test]
fn a_terminated_transient_child_waits_out_its_delay() {
    for (kind, waits) in [(Transient, true), (Permanent, false)] {
        let case = Case {
            name: format!("a delayed {kind:?} child is terminated"),
            shape: tree(Strategy::OneForOne, 1, vec![delayed(actor(kind))]),
            budget: Budget {
                role_requests: vec![Request::Terminate],
                ..Budget::default()
            },
            answers: vec![Answer::Restart],
        };
        let mut world = settled(&case, World::new(&case));
        world.request_role(&case, ROOT, &[0], Request::Terminate);
        let world = settled(&case, world);
        assert_eq!(world.timers.len(), usize::from(waits), "{}", case.name);
        assert_eq!(world.built.is_empty(), waits, "{}", case.name);
    }
}

/// A stop ends the delay a member waits out, also when a sibling's restart that
/// is about to take the member along waits for a construction.
#[test]
fn a_stop_ends_the_delay_of_a_member_that_a_sibling_takes_along() {
    let case = Case {
        name: "two delays and a construction".into(),
        shape: tree(
            Strategy::RestForOne,
            3,
            vec![
                delayed(actor(Permanent)),
                delayed(member(actor(Transient))),
                actor(Permanent),
            ],
        ),
        budget: Budget {
            crashes: 3,
            role_requests: vec![Request::Stop],
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let take = |world: World, is: &dyn Fn(&str) -> bool| take(&case, &world, is);
    let mut world = settled(&case, World::new(&case));
    let ids: Vec<_> = world.actors.keys().copied().collect();
    for id in ids {
        world = take(world, &|name| name == format!("actor {id} crashes"));
        world = take(world, &|name| name == format!("actor {id} ends, Restart"));
    }
    // The last child is being built when the first delay passes.
    world = take(world, &|name| name.ends_with(" elapses"));
    world.request_role(&case, ROOT, &[1], Request::Stop);
    assert_eq!(world.forest.ruling(ROOT, ix(1)), Ruling::Gone);
    let armed = |timer: &&(NodeId, ArmingId)| !world.disarmed.contains(&timer.1);
    assert_eq!(world.timers.iter().find(armed), None, "still armed");
}

/// The program ends while a supervisor and one below it both rebuild. Ending the
/// outer restart takes the inner supervisor down, and its restart with it.
#[test]
fn the_program_ends_during_two_nested_restarts() {
    let case = Case {
        name: "two nested restarts".into(),
        shape: tree(
            Strategy::OneForAll,
            5,
            vec![
                actor(Permanent),
                nested(
                    Permanent,
                    tree(Strategy::OneForOne, 5, vec![actor(Permanent)]),
                ),
                actor(Permanent),
            ],
        ),
        budget: Budget {
            crashes: 3,
            program_end: true,
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let take = |world: World, is: &dyn Fn(&str) -> bool| take(&case, &world, is);
    let crash = |world: World, below: bool| {
        let first = |actor: &Actor| actor.role == ix(0) && (actor.node != ROOT) == below;
        let id = *world
            .actors
            .iter()
            .find(|(_, actor)| first(actor))
            .unwrap()
            .0;
        let world = take(world, &|name| name == format!("actor {id} crashes"));
        take(world, &|name| name == format!("actor {id} ends, Restart"))
    };
    let mut world = crash(settled(&case, World::new(&case)), false);
    let last = format!("{ROOT:?} {:?} starts an actor", ix(2));
    while let Some(step) = world
        .steps(&case)
        .into_iter()
        .find(|step| step.1 && step.0 != last)
    {
        world = step.2;
    }
    // Only the last child is still to be built.
    let world = crash(crash(world, true), false);
    let world = settled(
        &case,
        take(world, &|name| name == "the program's end arrives"),
    );
    world.check_rest(&case);
}

/// The program's end cancels a construction. A restart that is still to run
/// brings back the other roles that the cancelled one took along.
#[test]
fn the_program_ends_with_a_restart_yet_to_run() {
    let case = Case {
        name: "a restart behind another".into(),
        shape: tree(
            Strategy::RestForOne,
            5,
            vec![
                delayed(actor(Permanent)),
                delayed(actor(Permanent)),
                actor(Permanent),
            ],
        ),
        budget: Budget {
            crashes: 3,
            program_end: true,
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let take = |world: World, is: &dyn Fn(&str) -> bool| take(&case, &world, is);
    let constructed = format!("{ROOT:?} is constructed");
    let mut world = World::new(&case);
    while let Some(step) = world
        .steps(&case)
        .into_iter()
        .find(|step| step.1 && step.0 != constructed)
    {
        world = step.2;
    }
    // Until the supervisor is constructed, its restarts wait.
    let ids: Vec<_> = world.actors.keys().copied().collect();
    let crash = |world: World, at: usize| {
        let id = ids[at];
        let world = take(world, &|name| name == format!("actor {id} crashes"));
        take(world, &|name| name == format!("actor {id} ends, Restart"))
    };
    let elapse =
        |world: World, arming: ArmingId| take(world, &|name| name == format!("{arming:?} elapses"));
    let armed = |world: &World| world.timers.iter().map(|timer| timer.1).max().unwrap();
    world = crash(world, 1);
    let second = armed(&world);
    world = crash(world, 0);
    let first = armed(&world);
    // The first child's restart answers for the third one too.
    world = crash(elapse(world, first), 2);
    world = elapse(world, second);
    // The second child's restart runs first.
    world = take(world, &|name| name == constructed);
    world = take(world, &|name| name == "the program's end arrives");
    let world = settled(&case, world);
    let up = |at: usize| world.forest.ruling(ROOT, ix(at)) == Ruling::Live;
    assert_eq!([0, 1, 2].map(up), [true, false, true]);
}

/// A deadline that finds nothing to cut leaves the program running, and its
/// supervisors with it.
#[test]
fn a_crash_after_a_cut_of_nothing_is_restarted() {
    let case = Case {
        name: "a cut of nothing".into(),
        shape: tree(Strategy::OneForOne, 1, vec![actor(Permanent)]),
        budget: Budget {
            crashes: 1,
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let mut world = settled(&case, World::new(&case));
    world.event(&case, Event::Cut);
    world.event(&case, Event::CutNothing);
    let crash = |(_, _, next): &(_, _, World)| next.left.crashes == 0;
    let crashed = world.steps(&case).into_iter().find(crash);
    let world = settled(&case, crashed.expect("the child is up").2);
    let outcomes: Vec<_> = world.raised.values().map(|raised| raised.outcome).collect();
    assert_eq!(outcomes, [Some(Outcome::Recovered)]);
}

/// Nothing returns in a replacement whose role is spent.
fn check_abandoned(forest: &Forest) {
    for (node, state) in &forest.nodes {
        if !forest.is_abandoned(*node) {
            continue;
        }
        let mut roles = state.roles.walk();
        let mut restarts = forest.recoveries.walk();
        assert!(
            !restarts.any(|(_, restart)| restart.node == *node)
                && !roles.any(|(role, slot)| {
                    let returning = forest.own_ruling(*node, role) != Ruling::Gone;
                    slot.occupant.is_some() && slot.state != State::Up && returning
                }),
            "a child comes back in a replacement that nothing waits for"
        );
    }
}

/// Take the step whose name `is` the one asked for.
fn take(case: &Case, world: &World, is: &dyn Fn(&str) -> bool) -> World {
    let step = world.steps(case).into_iter().find(|step| is(&step.0));
    step.expect("the step is possible").2
}

/// Take the steps the program takes by itself until none is left.
fn settled(case: &Case, mut world: World) -> World {
    while let Some((_, _, next)) = world.steps(case).into_iter().find(|(_, own, _)| *own) {
        world = next;
    }
    world
}

/// Two delays at once, one of which a stop or a group restart ends early.
#[test]
fn every_ordering_of_two_delays() {
    let pairs = STRATEGIES.into_iter().flat_map(|strategy| {
        [Permanent, Transient].map(|kind| {
            (
                format!("{strategy:?} [{kind:?} delayed, permanent delayed]"),
                tree(
                    strategy,
                    1,
                    vec![delayed(actor(kind)), delayed(actor(Permanent))],
                ),
            )
        })
    });
    let budget = Budget {
        crashes: 2,
        role_requests: vec![Request::Stop],
        ..Budget::default()
    };
    run(&pairs.collect::<Vec<_>>(), &[budget], &[Answer::Restart]);
}

/// A child that waits out a delay is asked to end while restarts of its
/// siblings overlap. Each crash counts as recovered only once its role is back.
#[test]
fn every_ordering_of_a_stop_during_overlapping_restarts() {
    let up = || actor(Permanent);
    let delays = || delayed(actor(Transient));
    let alone = vec![delays(), member(delays()), delays(), delays()];
    let fails = vec![member(up()), up(), delays(), up()];
    // The children that crash before and after the second one is back.
    let cases: [(_, &[usize], &[usize], u32); 2] =
        [(alone, &[0, 1, 2, 3], &[], 0), (fails, &[1, 3], &[0, 1], 1)];
    for (children, before, after, failures) in cases {
        let case = Case {
            name: format!("{children:?}"),
            shape: tree(Strategy::RestForOne, 9, children),
            budget: Budget {
                crashes: 4,
                failures,
                role_requests: vec![Request::Stop],
                ..Budget::default()
            },
            answers: vec![Answer::Restart],
        };
        let running = |world: &World, role: usize| {
            let mut actors = world.actors.iter();
            let found = actors.find(|(_, actor)| actor.role == ix(role));
            found.map(|(id, _)| *id)
        };
        let crash = |world: &World, role: usize| {
            let id = running(world, role).expect("the child is up");
            take(&case, world, &|name| name == format!("actor {id} crashes"))
        };
        let mut world = settled(&case, World::new(&case));
        for role in before {
            world = crash(&world, *role);
        }
        if !after.is_empty() {
            let old = running(&world, 1);
            let back = |world: &World| {
                let role = world.forest.role(ROOT, ix(1)).expect("it has the role");
                role.occupant.is_some() && running(world, 1) != old
            };
            while !back(&world) {
                let step = world.steps(&case).into_iter().find(|step| step.1);
                world = step.expect("the restart goes on").2;
            }
        }
        for role in after {
            world = crash(&world, *role);
        }
        explore(&case, world);
    }
}

#[test]
fn every_ordering_of_a_nested_supervisor() {
    run(&nested_trees(), &budgets(), &[Answer::Restart]);
}

#[test]
fn every_ordering_of_three_levels() {
    run(&deep_trees(), &budgets(), &[Answer::Restart]);
}

/// A member's start against a crash, its restart and each kind of end.
#[test]
fn every_ordering_of_a_member_start() {
    let budgets = budgets().into_iter().filter(|b| b.crashes == 1);
    let budgets: Vec<_> = budgets.map(|b| Budget { joins: 1, ..b }).collect();
    run(&growing_trees(), &budgets, &[Answer::Restart]);
}

#[test]
fn every_ordering_of_a_group() {
    run(&group_trees(), &budgets(), &[Answer::Restart]);
}

/// Groups with `#[background]` children among the others, and such a nested
/// supervisor.
#[test]
fn every_ordering_of_background_children() {
    let mut shapes = Vec::new();
    for strategy in STRATEGIES {
        for how in ["plain", "delayed"] {
            for marks in 1..8_u32 {
                let children = (0..3).map(|at| {
                    let child = if how == "delayed" && at == 1 {
                        delayed(actor(Permanent))
                    } else {
                        actor(Permanent)
                    };
                    if marks & (1 << at) == 0 {
                        child
                    } else {
                        background(child)
                    }
                });
                shapes.push((
                    format!("{strategy:?} {how} background({marks:03b})"),
                    tree(strategy, 1, children.collect()),
                ));
            }
        }
        for leaf in [
            background(actor(Permanent)),
            delayed(background(actor(Permanent))),
            actor(Permanent),
        ] {
            let name = format!("{strategy:?} [[{leaf:?}], background]");
            let inner = nested(Permanent, tree(Strategy::OneForOne, 0, vec![leaf]));
            let children = vec![inner, background(actor(Permanent))];
            shapes.push((name, tree(strategy, 1, children)));
        }
    }
    run(&shapes, &budgets(), &[Answer::Restart]);
}

/// A child that was asked to end crashes as it does, before or after a stop that
/// waits for the crash of its sibling. The child can be a supervisor.
#[test]
fn every_ordering_of_a_crash_during_a_requested_end() {
    let pairs = |first: &Child, intensity| {
        let mut shapes = Vec::new();
        for strategy in STRATEGIES {
            for sibling in [actor(Permanent), delayed(actor(Transient))] {
                for pair in [[first, &sibling], [&sibling, first]] {
                    shapes.push((
                        format!("{strategy:?} ({intensity}) {pair:?}"),
                        tree(strategy, intensity, pair.map(Clone::clone).to_vec()),
                    ));
                }
            }
        }
        shapes
    };
    let budget = [Budget {
        crashes: 2,
        role_requests: vec![Request::Stop],
        node_requests: vec![Request::Stop],
        ..Budget::default()
    }];
    let answers = [Answer::Restart, Answer::GiveUp, Answer::Escalate];
    for intensity in 0..2 {
        run(&pairs(&actor(Permanent), intensity), &budget, &answers);
    }
    let below = tree(Strategy::OneForOne, 0, vec![actor(Permanent)]);
    let below = nested(Permanent, below);
    run(&pairs(&below, 0), &budget, &[Answer::Restart]);
}

/// The program ends while a supervisor is rebuilt, and its new children crash or
/// were asked to end.
#[test]
fn every_ordering_of_a_rebuild_that_nothing_waits_for() {
    let shape = |child: Child, count| {
        let below = tree(Strategy::OneForAll, 0, vec![child; count]);
        let name = format!("[{below:?}]");
        (
            name,
            tree(Strategy::OneForOne, 1, vec![nested(Permanent, below)]),
        )
    };
    let budget = |crashes, roles: &[Request]| Budget {
        crashes,
        role_requests: roles.to_vec(),
        program_end: true,
        ..Budget::default()
    };
    let asked = budget(2, &[Request::Terminate, Request::Terminate]);
    let alone = [
        shape(actor(Permanent), 1),
        shape(delayed(actor(Transient)), 1),
    ];
    run(&alone, &[asked], &[Answer::Restart]);
    let crashed = budget(3, &[Request::Stop]);
    run(
        &[shape(actor(Permanent), 2)],
        &[crashed],
        &[Answer::Restart],
    );
}

/// Both supervisors of a group that runs are asked to stop while the restart
/// for a crash below each goes on, and another child crashes meanwhile.
#[test]
fn every_ordering_of_two_stops_that_wait() {
    let below = |count| {
        let below = tree(Strategy::OneForAll, 2, vec![actor(Permanent); count]);
        nested(Permanent, below)
    };
    let case = Case {
        name: "one_for_all [[permanent x 2], [permanent]]".into(),
        shape: tree(Strategy::OneForAll, 1, vec![below(2), below(1)]),
        budget: Budget {
            crashes: 3,
            node_requests: vec![Request::Stop, Request::Stop],
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let mut world = settled(&case, World::new(&case));
    let stops = world.sups.iter().filter(|(_, sup)| sup.parent.is_some());
    let stops: Vec<_> = stops.map(|(node, _)| format!("Stop {node:?}")).collect();
    for node in stops.iter().map(|stop| &stop["Stop ".len()..]) {
        let below = |(_, actor): &(&u64, &Actor)| format!("{:?}", actor.node) == node;
        let actor = *world.actors.iter().find(below).expect("it has a child").0;
        let crash = format!("actor {actor} crashes");
        world = take(&case, &world, &|name| *name == crash);
    }
    for stop in &stops {
        world = take(&case, &world, &|name| name == stop);
    }
    explore(&case, world);
}

/// A supervisor in a supervisor that is asked to end still reports a crash, next
/// to one of its sibling, while the stop of the whole tree waits.
#[test]
fn every_ordering_of_a_late_crash_below_a_requested_end() {
    let below = tree(Strategy::OneForOne, 1, vec![actor(Permanent)]);
    let case = |kind| {
        let group = vec![nested(Permanent, below.clone()), actor(Permanent)];
        let group = nested(kind, tree(Strategy::OneForAll, 1, group));
        Case {
            name: format!("[{kind:?} one_for_all]"),
            shape: tree(Strategy::OneForOne, 1, vec![group]),
            budget: Budget {
                crashes: 2,
                node_requests: vec![Request::Terminate, Request::Stop],
                ..Budget::default()
            },
            answers: vec![Answer::Restart],
        }
    };
    for kind in [Temporary, Permanent] {
        let case = case(kind);
        let world = settled(&case, World::new(&case));
        explore(&case, world);
    }
}

/// A supervisor gives up while a restart of its parent builds it, and the
/// parent has no restart left either, though a sibling waits out a delay. A late
/// crash below brings nothing back.
#[test]
fn every_ordering_of_a_late_crash_below_two_that_give_up() {
    let below = tree(Strategy::OneForOne, 0, vec![actor(Permanent); 2]);
    let children = vec![delayed(actor(Permanent)), nested(Permanent, below)];
    let case = Case {
        name: "rest_for_one [delayed, [permanent x 2]]".into(),
        shape: tree(Strategy::RestForOne, 1, children),
        budget: Budget {
            crashes: 4,
            node_requests: vec![Request::Stop],
            ..Budget::default()
        },
        answers: vec![Answer::Restart],
    };
    let world = settled(&case, World::new(&case));
    let world = take(&case, &world, &|name| name == "actor 1 crashes");
    explore(&case, world);
}

#[test]
fn every_ordering_of_a_hook_that_gives_up_or_escalates() {
    let crash = Budget {
        crashes: 1,
        ..Budget::default()
    };
    let stop = Budget {
        node_requests: vec![Request::Stop],
        ..crash.clone()
    };
    let child = Budget {
        role_requests: vec![Request::Stop],
        ..crash
    };
    let answers = [Answer::GiveUp, Answer::Escalate];
    run(&flat_trees(), &[stop.clone(), child.clone()], &answers);
    run(&nested_trees(), &[stop, child], &answers);
}

/// A crash that finds no restart left takes no sibling along, also when the
/// program is cut before that crash is over.
#[test]
fn every_ordering_of_a_late_crash_after_one_beyond_the_budget() {
    let budget = Budget {
        crashes: 3,
        node_requests: vec![Request::Stop],
        cut: true,
        ..Budget::default()
    };
    let shapes: Vec<_> = [Strategy::RestForOne, Strategy::OneForAll]
        .into_iter()
        .map(|strategy| {
            let shape = tree(strategy, 1, vec![actor(Permanent); 3]);
            (format!("{strategy:?} of three"), shape)
        })
        .collect();
    run(&shapes, &[budget], &[Answer::Restart]);
}
