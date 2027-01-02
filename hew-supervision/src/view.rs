//! How a role reads to a caller, worked out from the state (spec 5.10.1).

use std::collections::BTreeSet;

use super::roles::Role;
use super::{
    ArmingId, Command, End, Event, Fault, FaultId, Forest, NodeId, Occupant, Phase, Recovery,
    RecoveryId, Request, RoleIx, State,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Ruling {
    Live,
    /// Coming back, now or after a delay.
    Returning {
        delayed: bool,
    },
    Gone,
}

impl Forest {
    #[must_use]
    pub fn ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
        let own = self.own_ruling(node, role);
        // A set's member belongs to the supervisor that started it, so it is
        // gone with that one, though another takes its place.
        let member = self.role(node, role).is_some_and(|slot| slot.declared.set);
        if member && self.upward(node).any(|at| self.is_leaving_for_good(at)) {
            return Ruling::Gone;
        }
        // The outermost supervisor that is leaving decides for all below it.
        let mut over = None;
        for at in self.upward(node) {
            let Some(state) = self.nodes.get(&at) else {
                return Ruling::Gone;
            };
            if state.end.is_some() {
                over = Some(match state.parent {
                    Some((parent, role)) if self.replaces(parent, role, at) => {
                        self.own_ruling(parent, role)
                    }
                    _ => Ruling::Gone,
                });
            } else if let Some((parent, role)) = state.parent {
                // So does one that a restart is about to take. One that a
                // restart has just brought back holds only what will not
                // change again.
                if self.holds(parent, role, Occupant::Supervisor(at)) {
                    let above = self.own_ruling(parent, role);
                    let settled = over.unwrap_or(own) == Ruling::Gone
                        && !self.is_leaving(parent, role)
                        && !self.is_taken(parent, role);
                    if above != Ruling::Live && !settled {
                        over = Some(above);
                    }
                }
            }
        }
        let ruling = match over {
            Some(Ruling::Live) => Ruling::Gone,
            Some(over) => over,
            None => own,
        };
        if ruling == Ruling::Gone && self.comes_back_from_above(node, role) {
            return Ruling::Returning { delayed: false };
        }
        ruling
    }

    /// Whether `role`, or a supervisor above it, failed after a stop was
    /// requested, and a restart further up is still to take it along.
    fn comes_back_from_above(&self, node: NodeId, role: RoleIx) -> bool {
        if !self.holds_stop(node) {
            return false;
        }
        let mut late = false;
        for (at, role) in self.path((node, role)) {
            let Some(slot) = self.role(at, role) else {
                return false;
            };
            let returns = slot.declared.returns;
            let stays_down = match slot.state {
                State::Gone | State::GaveUp => true,
                State::Requested(request) => !returns.after(request),
                _ => !returns.crashed,
            };
            if slot.declared.set || stays_down || self.is_ruled_out(at, role) {
                return false;
            }
            // One that ends, or is certain to give up, restarts nothing, but can
            // itself come back.
            let restarts = !self.is_closing(at) && !self.is_refused(at, role);
            if late && restarts && self.is_to_be_taken(at, role) {
                return true;
            }
            late |= self.is_late(at, role);
        }
        false
    }

    /// Whether `role` failed after a stop was requested.
    pub(super) fn is_late(&self, node: NodeId, role: RoleIx) -> bool {
        self.nodes.get(&node).is_some_and(|state| {
            state.late.contains_key(&role) || state.failing.get(&role).is_some_and(|at| at.late)
        })
    }

    /// Whether the restart of a sibling will take `role`: one under way, one
    /// that waits out a delay, or one that follows a crash or a requested end,
    /// which can still wait itself.
    fn is_to_be_taken(&self, node: NodeId, role: RoleIx) -> bool {
        self.taker(node, role).is_some()
            || self.unruled_takers(node, role).next().is_some()
            || self.waits_for_delay(node, role)
            || self.takers(node, role).any(|other| {
                other != role
                    && !self.is_late(node, other)
                    && self.role(node, other).is_some_and(|slot| {
                        let asked = match slot.state {
                            State::Requested(request) => Some(request),
                            // A stop that covers both comes first.
                            _ if self.holds_stop(node) => None,
                            _ => self.held_request(node, other),
                        };
                        asked.is_some_and(|request| slot.declared.returns.after(request))
                    })
            })
    }

    /// Whether the supervisor `node` ends or a restart is to replace it.
    fn is_leaving_for_good(&self, node: NodeId) -> bool {
        self.nodes.get(&node).is_none_or(|state| {
            state.end.is_some()
                || state.parent.is_some_and(|(parent, role)| {
                    self.holds(parent, role, Occupant::Supervisor(node))
                        && (self.is_leaving(parent, role) || self.is_taken(parent, role))
                })
        })
    }

    /// The outermost supervisor at or above `node` that has begun to end.
    #[must_use]
    pub fn outermost_ending(&self, node: NodeId) -> Option<NodeId> {
        self.upward(node)
            .filter(|at| self.nodes.get(at).is_some_and(|node| node.end.is_some()))
            .last()
    }

    #[must_use]
    pub fn contains(&self, node: NodeId) -> bool {
        self.nodes.contains_key(&node)
    }

    /// Whether the occupant of `role` has begun to end or is about to be
    /// stopped.
    #[must_use]
    pub fn is_leaving(&self, node: NodeId, role: RoleIx) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.occupant.is_some() && slot.state != State::Up)
    }

    /// The request to end `role` that waits for a restart to settle.
    fn held_request(&self, node: NodeId, role: RoleIx) -> Option<Request> {
        let waiting = self.waiting.get(&(node, vec![role]));
        waiting.map(|held| held.rules).or_else(|| {
            let Some(Occupant::Supervisor(child)) = self.role(node, role)?.occupant else {
                return None;
            };
            self.nodes.get(&child)?.held.then_some(Request::Stop)
        })
    }

    /// Whether a request for the role that `path` reaches from `node` waits
    /// for an incarnation that returns.
    #[must_use]
    pub fn holds_request_for(&self, node: NodeId, path: &[RoleIx]) -> bool {
        match path {
            [] => false,
            [role] => {
                self.held_request(node, *role).is_some() && self.ruling(node, *role) != Ruling::Gone
            }
            [role, below @ ..] => {
                self.waiting.contains_key(&(node, path.to_vec()))
                    && self.ruling(node, *role) != Ruling::Gone
                    // One that ends passes on what its roles hold.
                    || self
                        .below(node, *role)
                        .any(|child| self.holds_request_for(child, below))
            }
        }
    }

    /// The supervisors of `role`: the one it holds, and one under construction
    /// for it.
    pub(super) fn below(&self, node: NodeId, role: RoleIx) -> impl Iterator<Item = NodeId> + '_ {
        self.nodes
            .iter()
            .filter(move |(_, child)| child.parent == Some((node, role)))
            .map(|(child, _)| *child)
    }

    /// Whether `role` holds `occupant`.
    #[must_use]
    pub fn holds(&self, node: NodeId, role: RoleIx, occupant: Occupant) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.occupant == Some(occupant))
    }

    /// How a child of `node` ends that came too late to be one.
    #[must_use]
    pub fn end_of_late_child(&self, node: NodeId) -> Request {
        let terminated = self.cut
            || self
                .upward(node)
                .any(|at| self.nodes.get(&at).is_some_and(|state| state.terminated));
        if terminated {
            Request::Terminate
        } else {
            Request::Stop
        }
    }

    /// Whether `recovery` still waits for `role` to be built.
    #[must_use]
    pub fn builds(&self, recovery: RecoveryId, role: RoleIx) -> bool {
        self.recoveries
            .get(recovery)
            .is_some_and(|recovery| recovery.phase == Phase::Building { role })
    }

    /// Whether a role of `node` still waits out the delay `arming`.
    #[must_use]
    pub fn awaits(&self, node: NodeId, arming: ArmingId) -> bool {
        self.recoveries.delayed_by(node, arming).is_some()
    }

    #[must_use]
    pub fn is_background(&self, node: NodeId, role: RoleIx) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.declared.background)
    }

    /// The supervisor `node` has started: the role it was made for is
    /// `#[background]` if every child it declares is. The role stays so while
    /// nothing is in it.
    pub(super) fn mark_background(&mut self, node: NodeId, background_sets: bool) {
        let Some(state) = self.nodes.get(&node) else {
            return;
        };
        let background = background_sets
            && state
                .roles
                .own()
                .iter()
                .all(|role| self.is_background(node, *role));
        if let Some((parent, role)) = state.parent {
            if let Some(above) = self.nodes.get_mut(&parent) {
                above.roles.set_background(role, background);
            }
        }
    }

    /// Whether `event`, not applied yet, is about `#[background]` children
    /// alone.
    #[must_use]
    pub fn is_background_event(&self, event: &Event) -> bool {
        match event {
            Event::Declared { declared, .. } => declared.background,
            Event::Installed { node, role, .. }
            | Event::Crashed { node, role, .. }
            | Event::Ended { node, role, .. }
            | Event::Built { node, role, .. }
            | Event::EndBegun { node, role, .. } => self.is_background(*node, *role),
            Event::DelayElapsed { node, arming } => {
                let recovery = self.recoveries.delayed_by(*node, *arming);
                recovery.is_some_and(|id| {
                    let mut failed = self.recoveries[&id].failed.iter();
                    failed.all(|role| self.is_background(*node, *role))
                })
            }
            Event::RequestRole { node, path, .. } => {
                matches!(path[..], [role] if self.is_background(*node, role))
            }
            _ => false,
        }
    }

    /// Whether `command`, which a background event led to, is about such a
    /// child as well. A group restart can take others with it.
    #[must_use]
    pub fn is_background_command(&self, command: &Command) -> bool {
        match command {
            Command::EndActor { node, role, .. }
            | Command::Build { node, role, .. }
            | Command::CancelBuild { node, role, .. }
            | Command::Spent { node, role }
            | Command::Restarting { node, role }
            | Command::Exhausted { node, role, .. } => self.is_background(*node, *role),
            Command::Arm { node, arming, .. } => self.is_background_event(&Event::DelayElapsed {
                node: *node,
                arming: *arming,
            }),
            Command::Settle { background, .. } => *background,
            // Its `Settle` follows.
            Command::Declined { .. } | Command::DiscardActor { .. } | Command::Disarm { .. } => {
                true
            }
            Command::EndNode { .. } | Command::Escalated { .. } | Command::FailProgram => false,
        }
    }

    /// The crashes a restart under way answers, with whether that restart waits
    /// out a delay.
    pub fn restarting_faults(&self) -> impl Iterator<Item = (FaultId, bool)> + '_ {
        self.faults.walk().filter_map(|(fault, state)| {
            let recovery = self.recoveries.get(state.owner?)?;
            Some((fault, matches!(recovery.phase, Phase::Delayed { .. })))
        })
    }

    /// The roles that a restart has yet to bring back, each once, except
    /// `#[background]` ones and those an ordinary crash stands for: such a
    /// crash, which a restart answers, stands for everything that restart
    /// takes. During its delay a restart owes what failed and what it has
    /// already stopped, and nothing unless `delays` count.
    #[must_use]
    pub fn foreground_returns(&self, delays: bool) -> BTreeSet<(NodeId, RoleIx)> {
        let is_delayed = |recovery: &Recovery| matches!(recovery.phase, Phase::Delayed { .. });
        let counts = |recovery: &Recovery| delays || !is_delayed(recovery);
        let ordinary = |id| {
            let crashes = self.faults.answered_by(id).map(|id| &self.faults[&id]);
            crashes.filter(|crash| !crash.background)
        };
        self.recoveries
            .walk()
            .filter(|(id, recovery)| counts(recovery) && ordinary(*id).next().is_none())
            .flat_map(|(_, recovery)| {
                let delayed = is_delayed(recovery);
                let down = |role: &RoleIx| {
                    let slot = self.role(recovery.node, *role);
                    slot.is_some_and(|slot| slot.state == State::Vacant)
                };
                let taken = recovery.taken.iter();
                let taken = taken.filter(move |role| !delayed || down(role));
                let roles = recovery.failed.iter().chain(taken);
                roles
                    .filter(|role| !recovery.back.contains(role))
                    .map(|role| (recovery.node, *role))
            })
            .filter(|(node, role)| {
                let mut restarts = self.recoveries.of(*node, *role);
                !self.is_background(*node, *role)
                    && !restarts.any(|(id, recovery)| {
                        counts(recovery)
                            && ordinary(id).any(|crash| (crash.node, crash.role) == (*node, *role))
                    })
            })
            .collect()
    }

    /// Whether work of the program waits for the end of what is in `role`: the
    /// stop of a supervisor above it, or a restart of an ordinary child that
    /// takes it or a supervisor above it.
    #[must_use]
    pub fn work_awaits_end(&self, node: NodeId, role: RoleIx) -> bool {
        self.is_ending(node) || self.path((node, role)).any(|at| self.serves_ordinary(at))
    }

    /// Whether a restart past its delay takes `role` and owes an ordinary child.
    fn serves_ordinary(&self, (node, role): (NodeId, RoleIx)) -> bool {
        let owed = self.foreground_returns(false);
        let mut restarts = self.recoveries.of(node, role);
        restarts.any(|(id, recovery)| {
            let mut crashes = self.faults.answered_by(id);
            let mut roles = recovery.failed.iter().chain(&recovery.taken);
            !matches!(recovery.phase, Phase::Delayed { .. })
                && !recovery.back.contains(&role)
                && (crashes.any(|id| !self.faults[&id].background)
                    || roles.any(|role| owed.contains(&(node, *role))))
        })
    }

    /// Each restart under way: whether it waits out a delay.
    pub fn restarts(&self) -> impl Iterator<Item = bool> + '_ {
        let all = self.recoveries.walk();
        all.map(|(_, recovery)| matches!(recovery.phase, Phase::Delayed { .. }))
    }

    /// Whether the occupant of `waiter`, or a supervisor above it, is being
    /// stopped by a restart that also takes `target` or a role above it, or
    /// that `target` waits for because it runs below: `target` returns only
    /// once `waiter` has ended.
    #[must_use]
    pub fn waits_on_own_stop(
        &self,
        waiter: (NodeId, RoleIx),
        target: &(NodeId, Vec<RoleIx>),
    ) -> bool {
        let within = self.supervisor_at(target);
        let target = self.way(target);
        let stopping = self.path(waiter).filter(|at| {
            self.role(at.0, at.1)
                .is_some_and(|slot| slot.state == State::Taken)
        });
        stopping
            .flat_map(|(node, role)| {
                let restarts = self.recoveries.of(node, role);
                restarts.filter(move |(_, recovery)| recovery.taken.contains(&role))
            })
            .any(|(_, recovery)| {
                target
                    .iter()
                    .any(|at| at.0 == recovery.node && recovery.taken.contains(&at.1))
                    || within.is_some_and(|within| self.is_below(recovery.node, within))
            })
    }

    /// Whether something below the supervisor in `role` still has to settle: a
    /// crash, a restart, or the end of a role that comes back. Each can end
    /// with that supervisor replaced.
    #[must_use]
    pub fn is_settling(&self, role: &(NodeId, Vec<RoleIx>)) -> bool {
        self.supervisor_at(role).is_some_and(|within| {
            let below = |node: NodeId| self.is_below(node, within);
            // A late crash on its own replaces nothing.
            let settles = |fault: &Fault| !fault.late || fault.owner.is_some();
            self.faults
                .walk()
                .any(|(_, fault)| settles(fault) && below(fault.node))
                || self
                    .recoveries
                    .walk()
                    .any(|(_, restart)| below(restart.node))
                || self.nodes.iter().any(|(node, state)| {
                    let mut roles = state.roles.walk();
                    below(*node)
                        && roles.any(|(role, slot)| {
                            // A crash without a record shows only here.
                            slot.state == State::Crashing
                                || matches!(self.own_ruling(*node, role), Ruling::Returning { .. })
                        })
                })
        })
    }

    /// The supervisor that holds the role `path` reaches from `node`.
    pub(super) fn supervisor_at(&self, (node, path): &(NodeId, Vec<RoleIx>)) -> Option<NodeId> {
        path.iter().try_fold(*node, |node, role| {
            match self.role(node, *role)?.occupant? {
                Occupant::Supervisor(child) => Some(child),
                Occupant::Actor(_) => None,
            }
        })
    }

    /// Whether a restart that waits out a delay will take `role`, or a role
    /// above it.
    #[must_use]
    pub fn waits_for_group(&self, role: &(NodeId, Vec<RoleIx>)) -> bool {
        self.way(role)
            .into_iter()
            .any(|(node, role)| self.waits_for_delay(node, role))
    }

    /// Whether a restart that waits out a delay can settle `role`: it brings
    /// back the role or one above it, or works below the supervisor in it.
    #[must_use]
    pub fn waits_on_delay(&self, role: &(NodeId, Vec<RoleIx>)) -> bool {
        let delayed = |recovery: &Recovery| matches!(recovery.phase, Phase::Delayed { .. });
        self.waits_for_group(role)
            || self.supervisor_at(role).is_some_and(|within| {
                let mut restarts = self.recoveries.walk();
                restarts
                    .any(|(_, recovery)| delayed(recovery) && self.is_below(recovery.node, within))
            })
    }

    /// Whether a restart of `node` that waits out a delay will take `role`.
    fn waits_for_delay(&self, node: NodeId, role: RoleIx) -> bool {
        self.takers(node, role).any(|failed| {
            self.recoveries.of(node, failed).any(|(_, recovery)| {
                matches!(recovery.phase, Phase::Delayed { role, .. } if role == failed)
            })
        })
    }

    /// The roles on the way to the one that `path` reaches from `node`, with
    /// those above, as far down as a supervisor is there.
    fn way(&self, (node, path): &(NodeId, Vec<RoleIx>)) -> Vec<(NodeId, RoleIx)> {
        let mut way = Vec::new();
        let mut at = Some(*node);
        for role in path {
            let Some(node) = at else { break };
            way.push((node, *role));
            at = self.below(node, *role).last();
        }
        if let Some(above) = self.nodes.get(node).and_then(|node| node.parent) {
            way.extend(self.path(above));
        }
        way
    }

    /// `role`, and the role of each supervisor above it.
    pub(super) fn path(
        &self,
        role: (NodeId, RoleIx),
    ) -> impl Iterator<Item = (NodeId, RoleIx)> + '_ {
        std::iter::successors(Some(role), |at| self.nodes.get(&at.0)?.parent)
    }

    /// Whether `role` still stands for `child`, which ends, or waits for its
    /// replacement. For one that gave up during the first construction of
    /// `parent`, only a restart makes that.
    fn replaces(&self, parent: NodeId, role: RoleIx, child: NodeId) -> bool {
        self.role(parent, role)
            .is_some_and(|slot| match slot.occupant {
                Some(held) => held == Occupant::Supervisor(child),
                None => {
                    !self.nodes[&parent].starting
                        || self.nodes[&child].end != Some(End::GaveUp)
                        || self.returns_by_restart(parent, role)
                }
            })
    }

    /// The members of `set` that run or come back.
    #[must_use]
    pub fn member_count(&self, node: NodeId, set: u32) -> usize {
        self.nodes
            .get(&node)
            .and_then(|state| state.roles.members(set))
            .map_or(0, |members| {
                let back = |role: &&RoleIx| self.own_ruling(node, **role) != Ruling::Gone;
                members.up + members.away.iter().filter(back).count()
            })
    }

    /// Whether `set` has `count` members or more. It looks at those that come
    /// back only if they decide.
    #[must_use]
    pub fn has_members(&self, node: NodeId, set: u32, count: usize) -> bool {
        let members = self
            .nodes
            .get(&node)
            .and_then(|state| state.roles.members(set));
        members.map_or(0, |members| members.up) >= count
            || members.is_some_and(|members| {
                members.up + members.away.len() >= count && self.member_count(node, set) >= count
            })
    }

    /// Whether a restart brings `role` back, which it does for no `temporary`
    /// one. One that its supervisor has no budget for does so only through the
    /// replacement of that supervisor.
    pub(super) fn returns_by_restart(&self, node: NodeId, role: RoleIx) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.declared.returns.crashed)
            && self.recoveries.of(node, role).any(|(_, recovery)| {
                recovery.taken.contains(&role)
                    && (recovery.phase != Phase::Waiting { granted: false }
                        || self.returns_from_crash(node))
            })
    }

    /// Whether the role of the supervisor `node` returns if `node` gives up.
    fn returns_from_crash(&self, node: NodeId) -> bool {
        let parent = self.nodes.get(&node).and_then(|state| state.parent);
        let slot = parent.and_then(|(parent, role)| self.role(parent, role));
        slot.is_some_and(|slot| {
            let returns = slot.declared.returns;
            !self.cut
                && returns.crashed
                && match slot.state {
                    State::Gone => false,
                    State::Requested(request) => returns.after(request),
                    _ => true,
                }
        })
    }

    #[must_use]
    pub fn own_ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
        let Some(slot) = self.role(node, role) else {
            return Ruling::Gone;
        };
        let returns = slot.declared.returns;
        let returning = |back: bool| {
            if back {
                Ruling::Returning { delayed: false }
            } else {
                Ruling::Gone
            }
        };
        // Its supervisor is certain to give up, and so returns or not.
        let given_up =
            matches!(slot.state, State::GaveUp | State::Vacant) && self.is_refused(node, role);
        if given_up {
            return returning(
                returns.crashed && !slot.declared.set && self.returns_from_crash(node),
            );
        }
        if self.delay_of(node, role).is_some() {
            return Ruling::Returning { delayed: true };
        }
        if slot.occupant.is_some() && slot.state != State::Up && self.is_abandoned(node) {
            return Ruling::Gone;
        }
        match slot.state {
            State::Gone => Ruling::Gone,
            State::Up if self.is_returning(node, role) => returning(true),
            State::Up => Ruling::Live,
            State::Requested(request) => {
                returning(returns.after(request) && self.can_return(node, role))
            }
            State::Crashing => returning(returns.crashed && self.can_return(node, role)),
            State::Taken => returning(returns.crashed && self.is_awaited(node, role)),
            State::GaveUp => returning(self.returns_by_restart(node, role)),
            State::Vacant => {
                let state = &self.nodes[&node];
                let back = if state.late.contains_key(&role) {
                    returns.crashed && self.is_to_be_taken(node, role)
                } else {
                    state.starting
                };
                returning(back || self.returns_by_restart(node, role))
            }
        }
    }

    /// Whether the supervisor could still bring `role` back after a failure:
    /// a delay, also that of a sibling whose restart takes it, a parent, a restart
    /// already granted or one that another crash is certain of takes over from
    /// a spent budget.
    pub(super) fn can_return(&self, node: NodeId, role: RoleIx) -> bool {
        let state = &self.nodes[&node];
        let Some(slot) = state.roles.get(role) else {
            return false;
        };
        if self.is_ruled_out(node, role) {
            return false;
        }
        // Another restart can still take one that failed late.
        if state.failing.get(&role).is_some_and(|at| at.late) {
            return self.is_to_be_taken(node, role) || self.returns_by_restart(node, role);
        }
        let affordable = |since: u64| self.spent(node, since) < state.intensity;
        // One that crashed before it was reported is judged once it is. A delay
        // is charged as it ends, so it always begins.
        let is_certain = |other: RoleIx| {
            let delays = |at: &Role| at.declared.backoff.is_some();
            let failing = state.failing.get(&other);
            failing.is_some_and(|at| affordable(at.since))
                || state.roles.get(other).is_some_and(delays)
        };
        state.parent.is_some()
            || slot.declared.backoff.is_some()
            || affordable(state.failing.get(&role).map_or(0, |at| at.since))
            || self.taker(node, role).is_some()
            || slot.declared.returns.crashed
                && (self.unruled_takers(node, role).any(is_certain)
                    || self.waits_for_delay(node, role))
    }

    /// Whether a running role is about to be replaced: a restart takes it, or
    /// a crash not yet ruled on will.
    /// The members of a group count as returning until the last one is back.
    pub(super) fn is_returning(&self, node: NodeId, role: RoleIx) -> bool {
        self.is_taken(node, role)
            || self
                .recoveries
                .of(node, role)
                .any(|(_, recovery)| recovery.back.contains(&role))
    }

    /// Whether a restart takes the occupant of `role`, or a crash not yet
    /// ruled on will.
    pub(super) fn is_taken(&self, node: NodeId, role: RoleIx) -> bool {
        let Some(slot) = self.role(node, role) else {
            return false;
        };
        if !slot.declared.returns.crashed {
            return false;
        }
        self.recoveries.of(node, role).any(|(_, recovery)| {
            !matches!(recovery.phase, Phase::Delayed { .. }) && recovery.taken.contains(&role)
        }) || self.unruled_takers(node, role).next().is_some()
    }

    /// The other roles whose crash is not ruled on yet and will take `role`. One
    /// with no restart left for it takes none.
    fn unruled_takers(&self, node: NodeId, role: RoleIx) -> impl Iterator<Item = RoleIx> + '_ {
        let crashed = |at: &Role| at.declared.returns.crashed;
        self.takers(node, role).filter(move |failed| {
            *failed != role
                && self.faults.waits_for_ruling(node, *failed)
                && self.role(node, *failed).is_some_and(crashed)
                && !self.is_ruled_out(node, *failed)
        })
    }
}
