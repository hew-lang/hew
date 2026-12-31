//! Restarts. A [`Recovery`] exists from the ruling that a role comes back to
//! the moment it is back or given up, and carries every crash it answers. The
//! code that stops and builds actors for it never holds it: it is told what
//! to do and reports the result.

use std::collections::BTreeSet;

use super::{
    Answer, ArmingId, Built, Command, End, Fault, FaultId, Forest, Heir, Held, NodeId, Occupant,
    Outcome, Request, RoleIx, State, Strategy,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct RecoveryId(pub(crate) u64);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum Phase {
    /// Waiting out a role's delay.
    Delayed { role: RoleIx, arming: ArmingId },
    /// Waiting for the construction under way. One the budget did not grant
    /// makes the supervisor give up once that is over.
    Waiting { granted: bool },
    /// Stopping the roles it takes, one at a time.
    Stopping,
    /// Starting them again, one at a time.
    Building { role: RoleIx },
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Recovery {
    pub(crate) node: NodeId,
    /// The roles whose failures it answers, and those it still has to bring
    /// back.
    pub(super) failed: BTreeSet<RoleIx>,
    pub(crate) taken: BTreeSet<RoleIx>,
    /// The roles it has brought back so far. They count as returning until
    /// the last one is.
    pub(super) back: BTreeSet<RoleIx>,
    pub(crate) phase: Phase,
    /// The role whose delay has passed, while the restart waits to begin.
    fired: Option<RoleIx>,
}

impl Recovery {
    fn new(node: NodeId, failed: BTreeSet<RoleIx>, taken: BTreeSet<RoleIx>, phase: Phase) -> Self {
        Self {
            node,
            failed,
            taken,
            back: BTreeSet::new(),
            phase,
            fired: None,
        }
    }

    /// The role whose delay it waits out, also once that has passed but the
    /// restart has yet to begin.
    fn delayed(&self) -> Option<RoleIx> {
        match self.phase {
            Phase::Delayed { role, .. } => Some(role),
            Phase::Waiting { granted: true } => self.fired,
            _ => None,
        }
    }
}

impl Forest {
    /// The restart `node` is carrying out. There is at most one.
    pub(super) fn active(&self, node: NodeId) -> Option<RecoveryId> {
        self.recoveries
            .iter()
            .find(|(_, recovery)| {
                recovery.node == node
                    && matches!(recovery.phase, Phase::Stopping | Phase::Building { .. })
            })
            .map(|(id, _)| *id)
    }

    /// The delay `role` waits out: its own, or that of a role its restart
    /// takes with it.
    pub(super) fn delay_of(&self, node: NodeId, role: RoleIx) -> Option<RecoveryId> {
        let vacant = self.role(node, role)?.state == State::Vacant;
        self.recoveries
            .iter()
            .find(|(_, recovery)| {
                recovery.node == node
                    && recovery
                        .delayed()
                        .is_some_and(|at| at == role || (vacant && recovery.taken.contains(&role)))
            })
            .map(|(id, _)| *id)
    }

    /// Whether a restart will bring `role` back.
    pub(super) fn is_awaited(&self, node: NodeId, role: RoleIx) -> bool {
        self.recoveries
            .values()
            .any(|recovery| recovery.node == node && recovery.taken.contains(&role))
    }

    /// The restart whose construction `node` is, until its role holds it.
    pub(super) fn builder(&self, node: NodeId) -> Option<RecoveryId> {
        let (parent, role) = self.nodes.get(&node)?.parent?;
        let holds = self.role(parent, role)?.occupant == Some(Occupant::Supervisor(node));
        self.recoveries
            .iter()
            .find(|(_, recovery)| {
                !holds && recovery.node == parent && recovery.phase == Phase::Building { role }
            })
            .map(|(id, _)| *id)
    }

    /// The roles a failure of `failed` takes, `failed` included.
    pub(super) fn selected(&self, node: NodeId, failed: RoleIx) -> BTreeSet<RoleIx> {
        let node = &self.nodes[&node];
        let from = &node.roles[&failed].declared;
        node.roles
            .iter()
            .filter(|(role, slot)| {
                **role == failed
                    || (slot.state != State::Gone
                        && !from.set
                        && match node.strategy {
                            Strategy::OneForOne => false,
                            Strategy::OneForAll => true,
                            Strategy::RestForOne => slot.declared.declaration > from.declaration,
                        })
            })
            .map(|(role, _)| *role)
            .collect()
    }

    pub(super) fn assign(&mut self, fault: FaultId, recovery: RecoveryId) {
        if let Some(fault) = self.faults.get_mut(&fault) {
            fault.owner = Some(recovery);
        }
    }

    /// Give everything `from` answers for to `into`.
    fn merge(&mut self, from: RecoveryId, into: RecoveryId) {
        let source = self.recoveries[&from].clone();
        if let Some(into) = self.recoveries.get_mut(&into) {
            if into.node == source.node {
                into.failed.extend(source.failed);
                into.taken.extend(source.taken);
            }
        }
        for fault in self.faults.values_mut() {
            if fault.owner == Some(from) {
                fault.owner = Some(into);
            }
        }
        for node in self.nodes.values_mut() {
            if node.heir == Some(Heir::Recovery(from)) {
                node.heir = Some(Heir::Recovery(into));
            }
        }
        self.drop_recovery(from);
    }

    fn drop_recovery(&mut self, id: RecoveryId) {
        let Some(recovery) = self.recoveries.remove(&id) else {
            return;
        };
        match recovery.phase {
            Phase::Delayed { arming, .. } => self.commands.push(Command::Disarm { arming }),
            Phase::Building { role } => self.commands.push(Command::CancelBuild {
                recovery: id,
                node: recovery.node,
                role,
            }),
            Phase::Waiting { .. } | Phase::Stopping => {}
        }
    }

    /// End `id` with `outcome`, which every crash it answers takes, and every
    /// later one below a supervisor it replaced.
    fn finish(&mut self, id: RecoveryId, outcome: Outcome) {
        let owned: Vec<_> = self
            .faults
            .iter()
            .filter(|(_, fault)| fault.owner == Some(id))
            .map(|(fault, _)| *fault)
            .collect();
        for fault in owned {
            self.settle(fault, outcome);
        }
        for node in self.nodes.values_mut() {
            if node.heir == Some(Heir::Recovery(id)) {
                node.heir = Some(Heir::Settled(outcome));
            }
        }
        self.drop_recovery(id);
    }

    /// `id` will not run: its supervisor ends, or the program does. Another
    /// restart that replaces the supervisor answers instead, if there is one.
    pub(super) fn abandon(&mut self, id: RecoveryId) {
        let Some(recovery) = self.recoveries.get(&id) else {
            return;
        };
        let (node, taken) = (recovery.node, recovery.taken.clone());
        let heir = if self.is_ending(node) {
            self.heir(node)
        } else {
            None
        };
        match heir {
            Some(Heir::Recovery(into)) if into != id => self.merge(id, into),
            Some(Heir::Settled(outcome)) => self.finish(id, outcome),
            _ => self.finish(id, Outcome::Unrecovered),
        }
        for role in taken {
            if self
                .role(node, role)
                .is_some_and(|slot| slot.state == State::Vacant)
            {
                self.spend(node, role);
            }
        }
    }

    fn open(&mut self, node: NodeId, role: RoleIx, phase: Phase) -> RecoveryId {
        let id = RecoveryId(self.fresh());
        let taken = self.selected(node, role);
        self.recoveries.insert(
            id,
            Recovery::new(node, BTreeSet::from([role]), taken, phase),
        );
        id
    }

    /// `role` failed and its kind brings it back.
    pub(super) fn fail(
        &mut self,
        node: NodeId,
        role: RoleIx,
        fault: Option<FaultId>,
        delays: bool,
        now: u64,
    ) {
        let id = self.open(node, role, Phase::Waiting { granted: true });
        if let Some(fault) = fault {
            self.assign(fault, id);
        }
        self.route(id, role, delays, now);
    }

    /// The restart already granted that takes `role` before it builds.
    pub(super) fn taker(&self, node: NodeId, role: RoleIx) -> Option<RecoveryId> {
        self.recoveries
            .iter()
            .find(|(_, recovery)| {
                recovery.node == node
                    && matches!(
                        recovery.phase,
                        Phase::Stopping | Phase::Waiting { granted: true }
                    )
                    && recovery
                        .failed
                        .iter()
                        .any(|failed| self.selected(node, *failed).contains(&role))
            })
            .map(|(id, _)| *id)
    }

    /// Decide how the failure `id` carries is answered. `delays`: the role's
    /// backoff applies to it.
    fn route(&mut self, id: RecoveryId, role: RoleIx, delays: bool, now: u64) {
        let node = self.recoveries[&id].node;
        if self.cut {
            self.abandon(id);
            return;
        }
        let carried = self.recoveries.remove(&id);
        let taker = self.taker(node, role);
        self.recoveries.extend(carried.map(|carried| (id, carried)));
        if let Some(taker) = taker {
            self.merge(id, taker);
            self.advance(node, now);
            return;
        }
        if delays && self.delay(id, role, now) {
            // It stops nothing before the delay is over.
            if let Some(recovery) = self.recoveries.get_mut(&id) {
                recovery.taken = BTreeSet::from([role]);
            }
            return;
        }
        let at = self.role(node, role).and_then(|slot| slot.failed_at);
        self.judge(id, at.unwrap_or(now), now);
    }

    /// Put `id` behind the delay of `role`, if it has one.
    fn delay(&mut self, id: RecoveryId, role: RoleIx, now: u64) -> bool {
        let node = self.recoveries[&id].node;
        let window = self.nodes[&node].window;
        let Some(delay) = self
            .role_mut(node, role)
            .and_then(|slot| slot.declared.backoff.as_mut())
            .map(|backoff| backoff.next(now, window))
        else {
            return false;
        };
        let arming = ArmingId(self.fresh());
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.phase = Phase::Delayed { role, arming };
        }
        self.commands.push(Command::Arm {
            node,
            arming,
            delay,
        });
        true
    }

    pub(super) fn delay_elapsed(&mut self, node: NodeId, arming: ArmingId, now: u64) {
        let found = self.recoveries.iter_mut().find(|(_, recovery)| {
            recovery.node == node
                && matches!(recovery.phase, Phase::Delayed { arming: at, .. } if at == arming)
        });
        let Some((id, recovery)) = found else {
            return;
        };
        recovery.fired = recovery.delayed();
        let (id, failed) = (*id, recovery.failed.clone());
        for role in failed {
            let taken = self.selected(node, role);
            if let Some(recovery) = self.recoveries.get_mut(&id) {
                recovery.taken.extend(taken);
            }
        }
        self.judge(id, now, now);
    }

    /// A request ends the role `id` waits to bring back. Roles it stopped
    /// with that one still return.
    pub(super) fn decline_delayed(&mut self, id: RecoveryId, role: RoleIx, now: u64) {
        let node = self.recoveries[&id].node;
        if self.recoveries[&id].delayed() != Some(role) {
            // It only waits along with the role that failed.
            if let Some(recovery) = self.recoveries.get_mut(&id) {
                recovery.taken.remove(&role);
            }
            self.spend(node, role);
            return;
        }
        let rest: BTreeSet<_> = self.recoveries[&id]
            .taken
            .iter()
            .copied()
            .filter(|at| {
                self.role(node, *at)
                    .is_some_and(|slot| *at != role && slot.state == State::Vacant)
            })
            .collect();
        self.finish(id, Outcome::Unrecovered);
        self.spend(node, role);
        if !rest.is_empty() {
            self.recoveries.insert(
                id,
                Recovery::new(node, rest.clone(), rest, Phase::Waiting { granted: true }),
            );
            self.resume_waiting(node, now);
        }
    }

    /// Begin a granted restart, or join the one still stopping its roles.
    fn carry_out(&mut self, id: RecoveryId, now: u64) {
        let node = self.recoveries[&id].node;
        if let Some(active) = self.active(node) {
            self.merge(id, active);
        } else if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.fired = None;
            recovery.phase = Phase::Stopping;
        }
        self.advance(node, now);
    }

    /// Charge `id` for a failure at `at`, and carry it out or give up as soon
    /// as no construction is under way.
    fn judge(&mut self, id: RecoveryId, at: u64, now: u64) {
        let node = self.recoveries[&id].node;
        let role = self.recoveries[&id].failed.iter().next().copied();
        let granted = self.charge(node, role, at, now);
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.phase = Phase::Waiting { granted };
        }
        self.resume_waiting(node, now);
    }

    /// Whether `node` is constructing a child: what it decides meanwhile
    /// applies afterwards.
    fn constructing(&self, node: NodeId) -> bool {
        self.nodes[&node].starting
            || self.active(node).is_some_and(|active| {
                matches!(self.recoveries[&active].phase, Phase::Building { .. })
            })
    }

    /// The most restarts that one window with `at` in it already holds. A
    /// crash hook can answer after a later crash was restarted, so the window
    /// can reach past `at`.
    pub(super) fn spent(&self, node: NodeId, at: u64) -> u64 {
        let node = &self.nodes[&node];
        let within = |from: u64| {
            let until = from.saturating_add(node.window);
            let held = |then: &&u64| (from..=until).contains(*then);
            (from <= at && at <= until).then(|| node.restarts.iter().filter(held).count() as u64)
        };
        // A fullest window begins at a restart or at `at` itself.
        let starts = node.restarts.iter().copied().chain([at]);
        starts.filter_map(within).max().unwrap_or(0)
    }

    fn charge(&mut self, node: NodeId, role: Option<RoleIx>, at: u64, now: u64) -> bool {
        let restarts = self.spent(node, at);
        let room = restarts < self.nodes[&node].intensity;
        if room {
            self.commands
                .extend(role.map(|role| Command::Restarting { node, role }));
        }
        let Some(node) = self.nodes.get_mut(&node) else {
            return false;
        };
        if !room && node.refused.is_none() {
            node.refused = role.map(|role| (role, restarts));
        }
        // A failure not yet judged still counts from when it happened.
        let oldest = node.roles.values().filter_map(|role| role.failed_at).min();
        let oldest = oldest.unwrap_or(now).min(now);
        let window = node.window;
        node.restarts
            .retain(|then| oldest.saturating_sub(*then) <= window);
        if room {
            node.restarts.push(at);
        }
        room
    }

    /// Apply what waited for a construction, unless one is still under way.
    pub(super) fn resume_waiting(&mut self, node: NodeId, now: u64) {
        while !self.is_ending(node) && !self.constructing(node) {
            let waiting = |wanted: bool| {
                self.recoveries
                    .iter()
                    .find(|(_, recovery)| {
                        recovery.node == node
                            && recovery.phase == Phase::Waiting { granted: wanted }
                    })
                    .map(|(id, _)| *id)
            };
            if waiting(false).is_some() {
                self.give_up(node, None, now);
                return;
            }
            let Some(id) = waiting(true) else {
                return;
            };
            self.carry_out(id, now);
        }
    }

    /// Take the restart of `node` as far as it goes without a report.
    pub(super) fn advance(&mut self, node: NodeId, now: u64) {
        let Some(id) = self.active(node) else {
            return;
        };
        if self.recoveries[&id].phase != Phase::Stopping {
            return;
        }
        self.take_roles(id);
        if !self.stop_next(id) {
            self.build_next(id, now);
        }
    }

    /// Work out which roles `id` takes, and take over their own restarts.
    fn take_roles(&mut self, id: RecoveryId) {
        let node = self.recoveries[&id].node;
        // What it has stopped and not brought back stays its own, whichever
        // role failed since.
        let mut taken: BTreeSet<_> = self.recoveries[&id]
            .taken
            .iter()
            .copied()
            .filter(|role| {
                self.role(node, *role)
                    .is_some_and(|slot| slot.state == State::Vacant)
            })
            .collect();
        for role in self.recoveries[&id].failed.clone() {
            taken.extend(self.selected(node, role));
        }
        let absorbed: Vec<_> = self
            .recoveries
            .iter()
            .filter(|(other, recovery)| {
                **other != id
                    && recovery.node == node
                    && match recovery.phase {
                        Phase::Delayed { role, .. } => taken.contains(&role),
                        Phase::Waiting { granted } => {
                            granted && recovery.failed.iter().all(|role| taken.contains(role))
                        }
                        Phase::Stopping | Phase::Building { .. } => false,
                    }
            })
            .map(|(other, _)| *other)
            .collect();
        for other in absorbed {
            taken.extend(self.recoveries[&other].taken.iter().copied());
            self.merge(other, id);
        }
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.taken = taken;
        }
    }

    /// Stop the next role `id` takes, last started first. Whether one is
    /// still ending.
    fn stop_next(&mut self, id: RecoveryId) -> bool {
        let recovery = &self.recoveries[&id];
        let node = recovery.node;
        let next = recovery
            .taken
            .iter()
            .filter_map(|role| Some((*role, self.role(node, *role)?)))
            .filter(|(_, slot)| slot.occupant.is_some())
            .max_by_key(|(_, slot)| slot.declared.start)
            .map(|(role, slot)| (role, slot.state, slot.occupant));
        let Some((role, state, occupant)) = next else {
            return false;
        };
        if state == State::Up {
            if let Some(Occupant::Supervisor(child)) = occupant {
                self.pass_on_stop(child);
                if let Some(child) = self.nodes.get_mut(&child) {
                    child.heir = Some(Heir::Recovery(id));
                }
            }
            self.end_occupant(node, role, State::Taken, Request::Stop);
        }
        true
    }

    /// A stop `child` holds is addressed to its role, so the replacement
    /// takes it (spec 5.10.3 rule 5).
    pub(super) fn pass_on_stop(&mut self, child: NodeId) {
        let Some(node) = self.nodes.get_mut(&child).filter(|node| node.held) else {
            return;
        };
        node.held = false;
        if let Some((parent, role)) = node.parent {
            if let Some(slot) = self.role_mut(parent, role) {
                slot.held = Some(Held::new(Request::Stop).with(slot.held));
            }
        }
    }

    /// Start the next role `id` brings back, or finish it.
    fn build_next(&mut self, id: RecoveryId, now: u64) {
        let Some(recovery) = self.recoveries.get(&id) else {
            return;
        };
        let node = recovery.node;
        for role in recovery.taken.clone() {
            let stays = self
                .role(node, role)
                .is_some_and(|slot| slot.state == State::Vacant && !slot.declared.returns.crashed);
            if stays {
                self.spend(node, role);
            }
        }
        let next = self.recoveries[&id]
            .taken
            .iter()
            .filter_map(|role| Some((*role, self.role(node, *role)?)))
            .filter(|(_, slot)| slot.state == State::Vacant)
            .min_by_key(|(_, slot)| slot.declared.start)
            .map(|(role, _)| role);
        if let Some(role) = next {
            if let Some(recovery) = self.recoveries.get_mut(&id) {
                recovery.phase = Phase::Building { role };
            }
            self.commands.push(Command::Build {
                recovery: id,
                node,
                role,
            });
            return;
        }
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.phase = Phase::Waiting { granted: true };
        }
        self.finish(id, Outcome::Recovered);
        self.resume_waiting(node, now);
    }

    pub(super) fn built(
        &mut self,
        id: RecoveryId,
        (node, role): (NodeId, RoleIx),
        built: Built,
        now: u64,
    ) {
        let fault = match built {
            Built::Faulted(fault) => fault,
            Built::Up(_) | Built::Nothing => None,
        };
        if let Some(fault) = fault {
            self.faults.insert(
                fault,
                Fault {
                    node,
                    role,
                    occupant: None,
                    owner: Some(id),
                },
            );
        }
        if !self.recoveries.contains_key(&id) {
            if let Built::Up(occupant) = built {
                self.discard(occupant);
            }
            if let Some(fault) = fault {
                self.dispose(fault, Answer::Restart);
            }
            return;
        }
        if let Built::Up(occupant) = built {
            self.install(node, role, occupant, now);
            // Back in place: another failure of it is another restart.
            if let Some(recovery) = self.recoveries.get_mut(&id) {
                recovery.taken.remove(&role);
                recovery.back.insert(role);
            }
            self.build_next(id, now);
            return;
        }
        // The replacement crashed in its `init`: a failure of its role, which
        // now also answers for the roles already brought back. What failed
        // before and is back does not fail again with it.
        let mut failed = self.recoveries[&id].failed.clone();
        failed.retain(|at| {
            self.role(node, *at)
                .is_some_and(|slot| slot.state == State::Vacant)
        });
        failed.insert(role);
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.phase = Phase::Waiting { granted: true };
            recovery.back.clear();
            recovery.failed = failed;
        }
        let alone = self.selected(node, role).len() == 1;
        if self.delay(id, role, now) {
            // Roles that do not depend on this one start without it.
            let rest: BTreeSet<_> = self.recoveries[&id]
                .taken
                .iter()
                .copied()
                .filter(|other| *other != role)
                .collect();
            if alone && !rest.is_empty() {
                let other = RecoveryId(self.fresh());
                self.recoveries.insert(
                    other,
                    Recovery::new(node, rest.clone(), rest, Phase::Stopping),
                );
                if let Some(recovery) = self.recoveries.get_mut(&id) {
                    recovery.taken = BTreeSet::from([role]);
                    recovery.failed = BTreeSet::from([role]);
                }
                self.build_next(other, now);
            } else {
                self.resume_waiting(node, now);
            }
            return;
        }
        let refused = self.recoveries.values().any(|recovery| {
            recovery.node == node && recovery.phase == Phase::Waiting { granted: false }
        });
        if refused || !self.charge(node, Some(role), now, now) {
            self.give_up(node, None, now);
            return;
        }
        if let Some(recovery) = self.recoveries.get_mut(&id) {
            recovery.phase = Phase::Stopping;
        }
        self.advance(node, now);
    }

    /// `node` cannot answer a failure: it ends, and its parent answers for
    /// everything still open below it.
    pub(super) fn give_up(&mut self, node: NodeId, fault: Option<FaultId>, now: u64) {
        if let (Some(fault), true) = (fault, self.constructing(node)) {
            let role = self.faults[&fault].role;
            let id = self.open(node, role, Phase::Waiting { granted: false });
            self.assign(fault, id);
            return;
        }
        if let Some((role, restarts)) = self.nodes[&node].refused {
            self.commands.push(Command::Exhausted {
                node,
                role,
                restarts,
            });
        }
        let parent = self.nodes[&node].parent;
        let slot = parent.and_then(|(at, role)| self.role(at, role));
        // What the parent rules by, before the end changes the role.
        let declined = slot.is_some_and(|slot| match slot.state {
            State::Requested(request) => !slot.declared.returns.after(request),
            // Its construction was cancelled, and nothing waits for it.
            State::Gone => true,
            _ => false,
        });
        let temporary = self.stays_down(node);
        let above = parent.filter(|(at, _)| !declined && !temporary && !self.is_ending(*at));
        let taker =
            above.map(|(at, role)| (self.open(at, role, Phase::Waiting { granted: true }), role));
        let heir = match taker {
            Some((id, _)) => Heir::Recovery(id),
            None if temporary => Heir::Settled(Outcome::Accepted),
            None => self
                .heir(node)
                .unwrap_or(Heir::Settled(Outcome::Unrecovered)),
        };
        self.pass_on_stop(node);
        if let Some(state) = self.nodes.get_mut(&node) {
            state.heir = Some(heir);
        }
        if let Some((at, role)) = parent {
            let holds = self.role(at, role).is_some_and(|slot| {
                slot.occupant == Some(Occupant::Supervisor(node)) && slot.state == State::Up
            });
            if holds {
                self.show_given_up(at, role);
            }
        }
        if parent.is_some() {
            self.commands.push(Command::Escalated {
                node,
                answered: taker.is_some(),
            });
        }
        // Ending abandons what `node` still carried to the heir set above.
        self.begin_end(node, End::GaveUp);
        if let Some(fault) = fault {
            match heir {
                Heir::Recovery(id) => self.assign(fault, id),
                Heir::Settled(outcome) => self.settle(fault, outcome),
            }
        }
        match taker {
            Some((id, role)) => self.route(id, role, true, now),
            None if parent.is_none() => self.commands.push(Command::FailProgram),
            None => {}
        }
    }
}
