//! How a role reads to a caller, worked out from the state (spec 5.10.1).

use super::{
    ArmingId, FaultId, Forest, NodeId, Occupant, Phase, RecoveryId, Request, Returns, RoleIx, State,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Ruling {
    Live,
    /// Coming back, now or after a delay.
    Returning {
        delayed: bool,
    },
    Gone,
}

impl Forest {
    pub(crate) fn ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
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
        match over {
            Some(Ruling::Live) => Ruling::Gone,
            Some(over) => over,
            None => own,
        }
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
    pub(crate) fn outermost_ending(&self, node: NodeId) -> Option<NodeId> {
        self.upward(node)
            .filter(|at| self.nodes.get(at).is_some_and(|node| node.end.is_some()))
            .last()
    }

    pub(crate) fn contains(&self, node: NodeId) -> bool {
        self.nodes.contains_key(&node)
    }

    /// Whether the occupant of `role` has begun to end or is about to be
    /// stopped.
    pub(crate) fn is_leaving(&self, node: NodeId, role: RoleIx) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.occupant.is_some() && slot.state != State::Up)
    }

    /// Whether a request to end `role` waits for a restart to settle.
    fn holds_request(&self, node: NodeId, role: RoleIx) -> bool {
        self.role(node, role).is_some_and(|slot| {
            slot.held.is_some()
                || matches!(slot.occupant, Some(Occupant::Supervisor(child))
                    if self.nodes.get(&child).is_some_and(|child| child.held))
        })
    }

    /// Whether a request for the role that `path` reaches from `node` waits
    /// for an incarnation that returns.
    pub(crate) fn holds_request_for(&self, node: NodeId, path: &[RoleIx]) -> bool {
        match path {
            [] => false,
            [role] => self.holds_request(node, *role) && self.ruling(node, *role) != Ruling::Gone,
            [role, below @ ..] => {
                self.role(node, *role)
                    .is_some_and(|slot| slot.passed.contains_key(below))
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
    fn below(&self, node: NodeId, role: RoleIx) -> impl Iterator<Item = NodeId> + '_ {
        self.nodes
            .iter()
            .filter(move |(_, child)| child.parent == Some((node, role)))
            .map(|(child, _)| *child)
    }

    /// Whether `role` holds `occupant`.
    pub(crate) fn holds(&self, node: NodeId, role: RoleIx, occupant: Occupant) -> bool {
        self.role(node, role)
            .is_some_and(|slot| slot.occupant == Some(occupant))
    }

    /// Whether `recovery` still waits for `role` to be built.
    pub(crate) fn builds(&self, recovery: RecoveryId, role: RoleIx) -> bool {
        self.recoveries
            .get(&recovery)
            .is_some_and(|recovery| recovery.phase == Phase::Building { role })
    }

    /// Whether a role of `node` still waits out the delay `arming`.
    pub(crate) fn awaits(&self, node: NodeId, arming: ArmingId) -> bool {
        self.recoveries.values().any(|recovery| {
            recovery.node == node
                && matches!(recovery.phase, Phase::Delayed { arming: at, .. } if at == arming)
        })
    }

    /// The crashes a restart under way answers, with whether that restart waits
    /// out a delay.
    pub(crate) fn restarting_faults(&self) -> impl Iterator<Item = (FaultId, bool)> + '_ {
        self.faults.iter().filter_map(|(fault, state)| {
            let recovery = self.recoveries.get(&state.owner?)?;
            Some((*fault, matches!(recovery.phase, Phase::Delayed { .. })))
        })
    }

    /// The roles that wait out a delay after an end that was no crash.
    pub(crate) fn delayed_returns(&self) -> impl Iterator<Item = (NodeId, RoleIx)> + '_ {
        self.recoveries.iter().filter_map(|(id, recovery)| {
            let Phase::Delayed { role, .. } = recovery.phase else {
                return None;
            };
            let answers = self.faults.values().any(|fault| fault.owner == Some(*id));
            (!answers).then_some((recovery.node, role))
        })
    }

    /// Whether a restart is under way: any, or one that is not waiting out a
    /// delay.
    #[cfg(target_arch = "wasm32")]
    pub(crate) fn is_restarting(&self, delayed: bool) -> bool {
        self.recoveries
            .values()
            .any(|recovery| delayed || !matches!(recovery.phase, Phase::Delayed { .. }))
    }

    /// Whether the occupant of `waiter`, or a supervisor above it, is being
    /// stopped by a restart that also takes `target` or a role above it, or
    /// that `target` waits for because it runs below: `target` returns only
    /// once `waiter` has ended.
    pub(crate) fn waits_on_own_stop(
        &self,
        waiter: (NodeId, RoleIx),
        target: &(NodeId, Vec<RoleIx>),
    ) -> bool {
        let within = self.supervisor_at(target);
        let target = self.way(target);
        self.recoveries.values().any(|recovery| {
            let taken = |role: &(NodeId, RoleIx)| {
                role.0 == recovery.node && recovery.taken.contains(&role.1)
            };
            self.path(waiter).any(|at| {
                taken(&at)
                    && self
                        .role(at.0, at.1)
                        .is_some_and(|slot| slot.state == State::Taken)
            }) && (target.iter().any(taken)
                || within.is_some_and(|within| self.is_below(recovery.node, within)))
        })
    }

    /// Whether something below the supervisor in `role` still has to settle: a
    /// crash, a restart, or the end of a role that comes back. Each can end
    /// with that supervisor replaced.
    pub(crate) fn is_settling(&self, role: &(NodeId, Vec<RoleIx>)) -> bool {
        self.supervisor_at(role).is_some_and(|within| {
            let below = |node: NodeId| self.is_below(node, within);
            self.faults.values().any(|fault| below(fault.node))
                || self.recoveries.values().any(|restart| below(restart.node))
                || self.nodes.iter().any(|(node, state)| {
                    let mut roles = state.roles.iter();
                    below(*node)
                        && roles.any(|(role, slot)| {
                            // A crash without a record shows only here.
                            slot.state == State::Crashing
                                || matches!(self.own_ruling(*node, *role), Ruling::Returning { .. })
                        })
                })
        })
    }

    /// Whether failures that have already happened will make a supervisor
    /// above `role` give up, which takes `role` with it: more of them wait for
    /// a ruling than its budget can restart. The role `waiter` and those above
    /// it do not count: they end only after what runs in them.
    pub(crate) fn is_failing_above(
        &self,
        (node, path): &(NodeId, Vec<RoleIx>),
        waiter: Option<(NodeId, RoleIx)>,
    ) -> bool {
        let Some((_, above)) = path.split_last() else {
            return false;
        };
        let Some(owner) = self.supervisor_at(&(*node, above.to_vec())) else {
            return false;
        };
        let within: Vec<_> = waiter
            .into_iter()
            .flat_map(|waiter| self.path(waiter))
            .collect();
        self.upward(owner).any(|at| self.will_give_up(at, &within))
    }

    /// Whether the failures `node` has yet to rule on outnumber the restarts
    /// it has left, leaving out the roles `within`.
    fn will_give_up(&self, node: NodeId, within: &[(NodeId, RoleIx)]) -> bool {
        let Some(state) = self.nodes.get(&node).filter(|state| state.end.is_none()) else {
            return false;
        };
        let builds = |role: &RoleIx| {
            self.recoveries.values().any(|recovery| {
                recovery.node == node && recovery.phase == Phase::Building { role: *role }
            })
        };
        if within
            .iter()
            .any(|(at, role)| *at == node && (state.starting || builds(role)))
        {
            // It rules on nothing until this construction is over.
            return false;
        }
        let refused = self.recoveries.values().any(|recovery| {
            recovery.node == node && recovery.phase == Phase::Waiting { granted: false }
        });
        if refused {
            return true;
        }
        // Also a replacement still being built, which rules once it is up.
        let nested_gives_up = |role: RoleIx| {
            self.below(node, role)
                .any(|child| self.will_give_up(child, within))
        };
        let nested_stops =
            |role: RoleIx| self.below(node, role).any(|child| self.nodes[&child].held);
        let failures: Vec<_> = state
            .roles
            .iter()
            .filter(|(role, _)| !within.contains(&(node, **role)))
            .flat_map(|(role, slot)| {
                let returns = slot.declared.returns;
                // A role that a stop brings back returns without its delay.
                let at_once = |request| {
                    returns.after(request) && (returns.stopped || slot.declared.backoff.is_none())
                };
                let fails = match slot.state {
                    State::Crashing => returns.crashed && slot.declared.backoff.is_none(),
                    State::Requested(request) => at_once(request),
                    State::Up | State::Vacant => {
                        returns != Returns::NEVER
                            && slot.declared.backoff.is_none()
                            && nested_gives_up(*role)
                    }
                    _ => false,
                };
                let now = fails && self.taker(node, *role).is_none();
                // A request it holds ends the replacement as well, and so does
                // a stop that a supervisor in it holds.
                let next = slot.held.is_some_and(|held| at_once(held.rules))
                    || nested_stops(*role) && at_once(Request::Stop);
                [now.then_some(slot.failed_at), next.then_some(None)]
            })
            .flatten()
            .collect();
        // A supervisor below that is about to give up fails after every restart
        // so far.
        let latest = state.restarts.iter().copied().max().unwrap_or(0);
        let spent = failures
            .iter()
            .map(|at| self.spent(node, at.unwrap_or(latest)))
            .max();
        spent.is_some_and(|spent| spent + failures.len() as u64 > state.intensity)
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
    pub(crate) fn waits_for_group(&self, role: &(NodeId, Vec<RoleIx>)) -> bool {
        self.way(role).into_iter().any(|(node, role)| {
            self.recoveries
                .values()
                .any(|recovery| match recovery.phase {
                    Phase::Delayed { role: failed, .. } => {
                        recovery.node == node && self.selected(node, failed).contains(&role)
                    }
                    _ => false,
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
    fn path(&self, role: (NodeId, RoleIx)) -> impl Iterator<Item = (NodeId, RoleIx)> + '_ {
        std::iter::successors(Some(role), |at| self.nodes.get(&at.0)?.parent)
    }

    /// Whether `role` still stands for `child`, or waits for its replacement.
    fn replaces(&self, parent: NodeId, role: RoleIx, child: NodeId) -> bool {
        self.role(parent, role).is_some_and(|slot| {
            slot.occupant
                .is_none_or(|held| held == Occupant::Supervisor(child))
        })
    }

    pub(crate) fn own_ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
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
        if self.delay_of(node, role).is_some() {
            return Ruling::Returning { delayed: true };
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
            State::GaveUp | State::Vacant => {
                let refused = self.recoveries.values().any(|recovery| {
                    recovery.node == node
                        && recovery.phase == Phase::Waiting { granted: false }
                        && recovery.failed.contains(&role)
                });
                let starting = self.nodes[&node].starting;
                returning(
                    (starting || self.is_awaited(node, role))
                        && (self.nodes[&node].parent.is_some() || !refused),
                )
            }
        }
    }

    /// Whether the supervisor could still bring `role` back after a failure:
    /// a delay, a parent or a restart already granted takes over from a spent
    /// budget.
    fn can_return(&self, node: NodeId, role: RoleIx) -> bool {
        let state = &self.nodes[&node];
        let slot = &state.roles[&role];
        state.parent.is_some()
            || slot.declared.backoff.is_some()
            || self.spent(node, slot.failed_at.unwrap_or(0)) < state.intensity
            || self.taker(node, role).is_some()
    }

    /// Whether a running role is about to be replaced: a restart takes it, or
    /// a crash not yet ruled on will.
    /// The members of a group count as returning until the last one is back.
    pub(super) fn is_returning(&self, node: NodeId, role: RoleIx) -> bool {
        self.is_taken(node, role)
            || self
                .recoveries
                .values()
                .any(|recovery| recovery.node == node && recovery.back.contains(&role))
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
        self.recoveries.values().any(|recovery| {
            recovery.node == node
                && !matches!(recovery.phase, Phase::Delayed { .. })
                && recovery.taken.contains(&role)
        }) || self.faults.values().any(|fault| {
            fault.node == node
                && fault.owner.is_none()
                && fault.role != role
                && self
                    .role(node, fault.role)
                    .is_some_and(|failed| failed.declared.returns.crashed)
                && self.selected(node, fault.role).contains(&role)
        })
    }
}
