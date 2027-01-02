//! Restarts. A [`Recovery`] exists from the ruling that a role comes back to
//! the moment it is back or given up, and carries every crash it answers. The
//! code that stops and builds actors for it never holds it: it is told what
//! to do and reports the result.

use std::collections::BTreeSet;

use super::{
    Answer, ArmingId, Built, Command, End, Fault, FaultId, Forest, Heir, Held, Node, NodeId,
    Occupant, Outcome, Phase, Plan, Recovery, RecoveryId, Request, Role, RoleIx, Stage, State,
    Strategy,
};

impl Strategy {
    /// Whether the failure of `from` takes its sibling `slot`.
    fn takes(self, from: &Role, slot: &Role) -> bool {
        slot.state != State::Gone
            && match self {
                Self::OneForOne => false,
                Self::OneForAll => true,
                Self::RestForOne => slot.declared.declaration > from.declared.declaration,
            }
    }
}

impl Forest {
    /// The restart `node` is carrying out. There is at most one.
    pub(super) fn active(&self, node: NodeId) -> Option<RecoveryId> {
        self.recoveries.first(node, Stage::Active)
    }

    /// The delay `role` waits out: its own, or that of a role its restart
    /// takes with it. One whose supervisor gives up over it waits for no delay.
    pub(super) fn delay_of(&self, node: NodeId, role: RoleIx) -> Option<RecoveryId> {
        if self.is_refused(node, role) {
            return None;
        }
        let vacant = self.role(node, role)?.state == State::Vacant;
        let mut along = None;
        for (id, recovery) in self.recoveries.of(node, role) {
            match recovery.delayed() {
                // Its own delay decides, whatever else takes it along.
                Some(at) if at == role => return Some(id),
                Some(_) if vacant && recovery.taken.contains(&role) => {
                    along = along.or(Some(id));
                }
                // This one brings it back sooner.
                None if recovery.taken.contains(&role)
                    && recovery.phase != (Phase::Waiting { granted: false }) =>
                {
                    return None;
                }
                _ => {}
            }
        }
        along
    }

    /// Whether the budget did not grant the restart of `role`.
    pub(super) fn is_refused(&self, node: NodeId, role: RoleIx) -> bool {
        self.recoveries.of(node, role).any(|(_, recovery)| {
            recovery.phase == Phase::Waiting { granted: false } && recovery.failed.contains(&role)
        })
    }

    /// Whether a restart will bring `role` back.
    pub(super) fn is_awaited(&self, node: NodeId, role: RoleIx) -> bool {
        self.recoveries
            .of(node, role)
            .any(|(_, recovery)| recovery.taken.contains(&role))
    }

    /// The restart whose construction `node` is, until its role holds it.
    pub(super) fn builder(&self, node: NodeId) -> Option<RecoveryId> {
        let (parent, role) = self.nodes.get(&node)?.parent?;
        let holds = self.role(parent, role)?.occupant == Some(Occupant::Supervisor(node));
        self.active(parent)
            .filter(|id| !holds && self.recoveries[id].phase == Phase::Building { role })
    }

    /// The roles whose failure takes `role`: itself and some outside a set.
    pub(super) fn takers(&self, node: NodeId, role: RoleIx) -> impl Iterator<Item = RoleIx> + '_ {
        let groups = |state: &&Node| state.strategy != Strategy::OneForOne;
        let own = self.nodes.get(&node).filter(groups);
        let own = own.map(|state| state.roles.own());
        let others = own.into_iter().flatten().copied();
        let others = others.filter(move |at| *at != role && self.takes(node, *at, role));
        std::iter::once(role).chain(others)
    }

    /// Whether a failure of `failed` takes other roles along. A member of a set
    /// fails alone.
    fn takes_others(&self, node: NodeId, failed: RoleIx) -> bool {
        self.nodes[&node].strategy != Strategy::OneForOne
            && self
                .role(node, failed)
                .is_some_and(|slot| !slot.declared.set)
    }

    /// Whether a failure of `failed` takes `role`.
    pub(super) fn takes(&self, node: NodeId, failed: RoleIx, role: RoleIx) -> bool {
        failed == role
            || self.takes_others(node, failed)
                && self.role(node, failed).is_some_and(|from| {
                    self.role(node, role)
                        .is_some_and(|slot| self.nodes[&node].strategy.takes(from, slot))
                })
    }

    /// The roles a failure of `failed` takes, `failed` included.
    pub(super) fn selected(&self, node: NodeId, failed: RoleIx) -> BTreeSet<RoleIx> {
        let mut selected = BTreeSet::from([failed]);
        if self.takes_others(node, failed) {
            let state = &self.nodes[&node];
            if let Some(from) = state.roles.get(failed) {
                let others = state.roles.walk();
                selected.extend(
                    others
                        .filter(|(_, slot)| state.strategy.takes(from, slot))
                        .map(|(role, _)| role),
                );
            }
        }
        selected
    }

    /// `id` answers for `fault`: a crash of the role it brings back, or below
    /// the supervisor there.
    pub(super) fn assign(&mut self, fault: FaultId, id: RecoveryId) {
        let Some(node) = self.recoveries.get(id).map(|recovery| recovery.node) else {
            return;
        };
        let Fault { node: at, role, .. } = self.faults[&fault];
        let within = self.path((at, role)).find(|(at, _)| *at == node);
        self.faults.assign(fault, id, within.unwrap_or((at, role)));
    }

    /// Give everything `from` answers for to `into`.
    fn merge(&mut self, from: RecoveryId, into: RecoveryId) {
        let Recovery {
            node,
            failed,
            taken,
            ..
        } = self.recoveries[&from].clone();
        if self
            .recoveries
            .get(into)
            .is_some_and(|into| into.node == node)
        {
            // What has stopped already, alone, leaves the plan as it is.
            let more = failed.iter().any(|role| self.takes_others(node, *role))
                || taken.iter().any(|role| {
                    let slot = self.role(node, *role);
                    slot.is_some_and(|slot| slot.occupant.is_some())
                });
            if more || !matches!(self.recoveries[&into].plan, Plan::Stops(_)) {
                self.recoveries.set_plan(into, Plan::Open);
            }
            self.recoveries.extend(into, failed, taken);
        }
        let answered: Vec<_> = self.faults.answered_by(from).collect();
        for fault in answered {
            self.assign(fault, into);
        }
        for node in self.nodes.values_mut() {
            if node.heir == Some(Heir::Recovery(from)) {
                node.heir = Some(Heir::Recovery(into));
            }
        }
        self.drop_recovery(from);
    }

    fn drop_recovery(&mut self, id: RecoveryId) {
        let Some(recovery) = self.recoveries.remove(id) else {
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
        let owned: Vec<_> = self.faults.answered_by(id).collect();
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
        let Some(recovery) = self.recoveries.get(id) else {
            return;
        };
        let (node, phase, taken) = (recovery.node, recovery.phase, recovery.taken.clone());
        // Otherwise another restart can still bring back what this one took.
        let ends = self.cut || self.is_ending(node);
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
            let vacant = self
                .role(node, role)
                .is_some_and(|slot| slot.state == State::Vacant);
            if vacant && (ends || phase == Phase::Building { role } || !self.is_awaited(node, role))
            {
                self.spend(node, role);
            }
        }
    }

    /// Once `role` is spent, nothing restarts below the supervisor that is under
    /// construction for it.
    pub(super) fn leave_replacement(&mut self, node: NodeId, role: RoleIx) {
        let left: Vec<_> = self.below(node, role).collect();
        for at in left {
            self.abandon_below(at);
            self.end_late(at);
        }
    }

    /// Abandon every restart in and below `node`.
    pub(super) fn abandon_below(&mut self, node: NodeId) {
        let below: Vec<_> = self
            .recoveries
            .walk()
            .filter(|(_, recovery)| self.is_below(recovery.node, node))
            .map(|(id, _)| id)
            .collect();
        for recovery in below {
            self.abandon(recovery);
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

    /// `role` failed while a stop waited, so only a restart of others brings it
    /// back (spec 5.3).
    pub(super) fn fail_late(
        &mut self,
        node: NodeId,
        role: RoleIx,
        fault: Option<(FaultId, Answer)>,
    ) {
        if let Some(taker) = self.taker(node, role) {
            let id = self.open(node, role, Phase::Waiting { granted: true });
            if let Some((fault, _)) = fault {
                self.assign(fault, id);
            }
            self.merge(id, taker);
        } else {
            self.leave_late(node, role, fault);
        }
    }

    /// `role` stays down, and `fault` open, until a restart takes the role along
    /// or `node` ends.
    pub(super) fn leave_late(
        &mut self,
        node: NodeId,
        role: RoleIx,
        fault: Option<(FaultId, Answer)>,
    ) {
        if let Some(state) = self.nodes.get_mut(&node) {
            state.late.entry(role).or_default().extend(fault);
        }
    }

    /// The restart already granted that takes `role` before it builds.
    pub(super) fn taker(&self, node: NodeId, role: RoleIx) -> Option<RecoveryId> {
        if self.is_ruled_out(node, role) {
            return None;
        }
        self.takers(node, role)
            .flat_map(|failed| {
                let restarts = self.recoveries.of(node, failed);
                restarts.filter(move |(_, recovery)| {
                    recovery.failed.contains(&failed)
                        || recovery.phase == Phase::Stopping && recovery.taken.contains(&role)
                })
            })
            .filter(|(_, recovery)| {
                matches!(
                    recovery.phase,
                    Phase::Stopping | Phase::Waiting { granted: true }
                )
            })
            .map(|(id, _)| id)
            .min()
    }

    /// Decide how the failure `id` carries is answered. `delays`: the role's
    /// backoff applies to it.
    fn route(&mut self, id: RecoveryId, role: RoleIx, delays: bool, now: u64) {
        let node = self.recoveries[&id].node;
        if self.cut {
            self.abandon(id);
            return;
        }
        let carried = self.recoveries.remove(id);
        let taker = self.taker(node, role);
        if let Some(carried) = carried {
            self.recoveries.insert(id, carried);
        }
        if let Some(taker) = taker {
            self.merge(id, taker);
            self.advance(node, now);
            return;
        }
        if delays && self.delay(id, role, now) {
            // It stops nothing before the delay is over.
            let failed = self.recoveries[&id].failed.clone();
            self.recoveries.replace(id, failed, BTreeSet::from([role]));
            return;
        }
        let failing = self.nodes[&node].failing.get(&role).copied();
        let at = failing.map(|failing| failing.since);
        self.judge(id, at.unwrap_or(now), now);
    }

    /// Put `id` behind the delay of `role`, if it has one.
    fn delay(&mut self, id: RecoveryId, role: RoleIx, now: u64) -> bool {
        let node = self.recoveries[&id].node;
        let window = self.nodes[&node].window;
        let Some(delay) = self
            .nodes
            .get_mut(&node)
            .and_then(|node| node.roles.backoff(role))
            .map(|backoff| backoff.next(now, window))
        else {
            return false;
        };
        let arming = ArmingId(self.fresh());
        self.recoveries
            .set_phase(id, Phase::Delayed { role, arming });
        self.commands.push(Command::Arm {
            node,
            arming,
            delay,
        });
        true
    }

    pub(super) fn delay_elapsed(&mut self, node: NodeId, arming: ArmingId, now: u64) {
        let Some(id) = self.recoveries.delayed_by(node, arming) else {
            return;
        };
        for role in self.recoveries[&id].failed.clone() {
            let taken = self.selected(node, role);
            self.recoveries.extend(id, BTreeSet::new(), taken);
        }
        self.judge(id, now, now);
    }

    /// A request ends the role `id` waits to bring back, so no restart answers
    /// its crash any more. Roles it stopped with that one still return.
    pub(super) fn decline_delayed(&mut self, id: RecoveryId, role: RoleIx, now: u64) {
        let node = self.recoveries[&id].node;
        let failed: Vec<_> = self
            .recoveries
            .of(node, role)
            .filter(|(other, recovery)| *other == id || recovery.failed.contains(&role))
            .map(|(other, _)| other)
            .collect();
        for other in failed {
            // One that has brought the role back has answered its crash.
            if !self.recoveries[&other].back.contains(&role) {
                self.pass_on(other, role, Heir::Settled(Outcome::Unrecovered));
            }
            if other != id {
                self.recoveries.drop_failed(other, role);
            }
        }
        if self.recoveries[&id].delayed() != Some(role) {
            // It only waits along with the role that failed last.
            self.recoveries.drop_failed(id, role);
            self.spend(node, role);
            return;
        }
        let mut failed = self.recoveries[&id].failed.clone();
        failed.remove(&role);
        let mut rest: BTreeSet<_> = self.recoveries[&id]
            .taken
            .iter()
            .copied()
            .filter(|at| {
                self.role(node, *at)
                    .is_some_and(|slot| *at != role && slot.state == State::Vacant)
                    && self.other_taker(id, *at).is_none()
            })
            .collect();
        rest.extend(&failed);
        // What another restart brings back, that one answers for.
        for at in self.recoveries[&id].taken.clone() {
            if at != role && !rest.contains(&at) {
                if let Some(other) = self.other_taker(id, at) {
                    self.pass_on(id, at, Heir::Recovery(other));
                }
            }
        }
        if rest.is_empty() {
            // Whatever else it answers for is back.
            self.finish(id, Outcome::Recovered);
            self.spend(node, role);
            return;
        }
        // What the others crashed with is still answered by their return.
        self.drop_recovery(id);
        self.spend(node, role);
        self.recoveries.insert(
            id,
            Recovery::new(node, failed, rest, Phase::Waiting { granted: true }),
        );
        self.resume_waiting(node, now);
    }

    /// `heir` answers instead of `id` for what failed in or below `role`.
    fn pass_on(&mut self, id: RecoveryId, role: RoleIx, heir: Heir) {
        let node = self.recoveries[&id].node;
        let own: Vec<_> = self
            .faults
            .answered_by(id)
            .filter(|fault| self.faults[fault].role == role)
            .collect();
        for fault in own {
            match heir {
                Heir::Recovery(other) => self.assign(fault, other),
                Heir::Settled(outcome) => self.settle(fault, outcome),
            }
        }
        let below: Vec<_> = self
            .nodes
            .iter()
            .filter(|(_, below)| below.heir == Some(Heir::Recovery(id)))
            .filter_map(|(below, state)| Some((*below, state.parent?)))
            .filter(|(_, parent)| self.path(*parent).any(|at| at == (node, role)))
            .map(|(below, _)| below)
            .collect();
        for below in below {
            if let Some(below) = self.nodes.get_mut(&below) {
                below.heir = Some(heir);
            }
        }
    }

    /// Another restart than `id` that has yet to bring `role` back.
    fn other_taker(&self, id: RecoveryId, role: RoleIx) -> Option<RecoveryId> {
        let node = self.recoveries[&id].node;
        let mut others = self.recoveries.of(node, role);
        others
            .find(|(other, recovery)| *other != id && recovery.taken.contains(&role))
            .map(|(other, _)| other)
    }

    /// Begin a granted restart, or join the one still stopping its roles.
    fn carry_out(&mut self, id: RecoveryId, now: u64) {
        let node = self.recoveries[&id].node;
        if let Some(active) = self.active(node) {
            self.merge(id, active);
        } else {
            self.recoveries.set_phase(id, Phase::Stopping);
        }
        self.advance(node, now);
    }

    /// Charge `id` for a failure at `at`, and carry it out or give up as soon
    /// as no construction is under way.
    fn judge(&mut self, id: RecoveryId, at: u64, now: u64) {
        let node = self.recoveries[&id].node;
        let role = self.recoveries[&id].failed.iter().next().copied();
        let granted = self.charge(node, role, at, now);
        self.recoveries.set_phase(id, Phase::Waiting { granted });
        self.rule_out_all_failing(node);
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
        let Node {
            restarts, window, ..
        } = &self.nodes[&node];
        let before = |then: u64| restarts.partition_point(|at| *at < then);
        // A fullest window begins at a restart or at `at` itself.
        let first = before(at.saturating_sub(*window));
        let starts = restarts[first..].iter().copied();
        let mut most = 0;
        for from in starts.take_while(|from| *from <= at).chain([at]) {
            let until = from.saturating_add(*window);
            let held = restarts.partition_point(|then| *then <= until) - before(from);
            most = most.max(held as u64);
            if restarts.last().is_none_or(|last| *last <= until) {
                // A window that begins later holds no more.
                break;
            }
        }
        most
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
        // With the last restart spent, other roles may not return.
        self.all_changed |= restarts + 1 >= node.intensity;
        if !room && node.refused.is_none() {
            node.refused = role.map(|role| (role, restarts));
        }
        let window = node.window;
        let passed = |then: u64, by: u64| by.saturating_sub(then) > window;
        if node.restarts.first().is_some_and(|then| passed(*then, now)) {
            // A failure not yet judged still counts from when it happened.
            let since = node.failing.values().map(|failing| failing.since);
            let oldest = since.min().unwrap_or(now).min(now);
            node.restarts.retain(|then| !passed(*then, oldest));
        }
        if room {
            let place = node.restarts.partition_point(|then| *then <= at);
            node.restarts.insert(place, at);
        }
        room
    }

    /// Rule out each role that a spent budget has no restart left for.
    pub(super) fn rule_out_all_failing(&mut self, node: NodeId) {
        let state = &self.nodes[&node];
        if state.has_spent_budget() {
            let all: Vec<_> = state.failing.keys().copied().collect();
            self.rule_out_failing(node, all);
        }
    }

    /// The same for some roles. One whose occupant has ended after its failure
    /// is ruled on already, and one with a delay of its own returns.
    pub(super) fn rule_out_failing(
        &mut self,
        node: NodeId,
        roles: impl IntoIterator<Item = RoleIx>,
    ) {
        for role in roles {
            let state = &self.nodes[&node];
            let open = state.has_spent_budget()
                && state.failing.get(&role).is_some_and(|at| !at.beyond)
                && state.roles.get(role).is_some_and(|slot| {
                    slot.declared.backoff.is_none()
                        && matches!(slot.state, State::Crashing | State::Requested(_))
                });
            if open {
                self.rule_out(node, role);
            }
        }
    }

    /// Apply what waited for a construction, unless one is still under way.
    pub(super) fn resume_waiting(&mut self, node: NodeId, now: u64) {
        while !self.is_ending(node) && !self.constructing(node) {
            if self.recoveries.first(node, Stage::Refused).is_some() {
                self.give_up(node, None, now);
                return;
            }
            let Some(id) = self.recoveries.first(node, Stage::Granted) else {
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
        if self.recoveries[&id].plan == Plan::Open {
            self.take_roles(id);
        }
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
        let absorbed: BTreeSet<_> = taken
            .iter()
            .flat_map(|role| self.recoveries.of(node, *role))
            .filter(|(other, recovery)| {
                *other != id
                    && match recovery.phase {
                        Phase::Delayed { role, .. } => taken.contains(&role),
                        Phase::Waiting { granted } => {
                            granted && recovery.failed.iter().all(|role| taken.contains(role))
                        }
                        Phase::Stopping | Phase::Building { .. } => false,
                    }
            })
            .map(|(other, _)| other)
            .collect();
        for other in absorbed {
            taken.extend(self.recoveries[&other].taken.iter().copied());
            self.merge(other, id);
        }
        let stops = self.in_start_order(node, &taken, |slot| slot.occupant.is_some());
        for role in self.recoveries[&id].taken.clone().difference(&taken) {
            self.recoveries.let_go(id, *role);
        }
        for role in &taken {
            let state = self.nodes.get_mut(&node);
            let late = state.and_then(|state| state.late.remove(role));
            for (fault, _) in late.into_iter().flatten() {
                self.assign(fault, id);
            }
        }
        self.recoveries.extend(id, BTreeSet::new(), taken);
        self.recoveries.set_plan(id, Plan::Stops(stops));
    }

    /// No restart that took `role` along brings it back.
    pub(super) fn leave_restarts(&mut self, node: NodeId, role: RoleIx) {
        let left: Vec<_> = self
            .recoveries
            .of(node, role)
            .filter(|(_, recovery)| !recovery.failed.contains(&role))
            .map(|(id, _)| id)
            .collect();
        for id in left {
            self.recoveries.let_go(id, role);
        }
    }

    /// The roles in `taken` that `are` holds for, in start order.
    fn in_start_order(
        &self,
        node: NodeId,
        taken: &BTreeSet<RoleIx>,
        are: impl Fn(&Role) -> bool,
    ) -> Vec<(u32, RoleIx)> {
        let mut order: Vec<_> = taken
            .iter()
            .filter_map(|role| {
                let slot = self.role(node, *role).filter(|slot| are(slot))?;
                Some((slot.declared.start, *role))
            })
            .collect();
        order.sort_unstable();
        order
    }

    /// The next role in the plan of `id` that `is` holds for.
    fn next_planned(&mut self, id: RecoveryId, is: impl Fn(&Role) -> bool) -> Option<RoleIx> {
        loop {
            let recovery = &self.recoveries[&id];
            let (Plan::Stops(plan) | Plan::Builds(plan)) = &recovery.plan else {
                return None;
            };
            let role = plan.last()?.1;
            if recovery.taken.contains(&role) && self.role(recovery.node, role).is_some_and(&is) {
                return Some(role);
            }
            self.recoveries.skip(id);
        }
    }

    /// Stop the next role `id` takes, last started first. Whether one is
    /// still ending.
    fn stop_next(&mut self, id: RecoveryId) -> bool {
        let Some(role) = self.next_planned(id, |slot| slot.occupant.is_some()) else {
            return false;
        };
        let node = self.recoveries[&id].node;
        let Some((state, occupant)) = self
            .role(node, role)
            .map(|slot| (slot.state, slot.occupant))
        else {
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
            if self.role(parent, role).is_some() {
                self.wait(parent, vec![role], Held::new(Request::Stop));
            }
        }
    }

    /// Start the next role `id` brings back, or finish it.
    fn build_next(&mut self, id: RecoveryId, now: u64) {
        let Some(recovery) = self.recoveries.get(id) else {
            return;
        };
        let node = recovery.node;
        if !matches!(recovery.plan, Plan::Builds(_)) {
            let taken = recovery.taken.clone();
            let vacated = |slot: &Role| slot.state == State::Vacant;
            let mut builds = self.in_start_order(node, &taken, vacated);
            builds.reverse();
            builds.retain(|(_, role)| {
                let returns = self
                    .role(node, *role)
                    .is_some_and(|slot| slot.declared.returns.crashed);
                if !returns {
                    self.spend(node, *role);
                }
                returns
            });
            self.recoveries.set_plan(id, Plan::Builds(builds));
        }
        let next = self.next_planned(id, |slot| slot.state == State::Vacant);
        if let Some(role) = next {
            self.recoveries.set_phase(id, Phase::Building { role });
            self.commands.push(Command::Build {
                recovery: id,
                node,
                role,
            });
            return;
        }
        self.recoveries
            .set_phase(id, Phase::Waiting { granted: true });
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
        let met = |fault: FaultId| !self.faults[&fault].late;
        let late = self.holds_stop(node) && !self.faults.answered_by(id).any(met);
        if let Some(fault) = fault {
            self.faults.insert(
                fault,
                Fault {
                    node,
                    role,
                    occupant: None,
                    late,
                    background: self.is_background(node, role),
                    owner: self.recoveries.contains(id).then_some(id),
                },
            );
        }
        if !self.recoveries.contains(id) {
            if let Built::Up(occupant) = built {
                self.discard(node, occupant);
            }
            if let Some(fault) = fault {
                self.dispose(fault, Answer::Restart);
            }
            return;
        }
        if let Built::Up(occupant) = built {
            self.install(node, role, occupant, now);
            // Back in place: another failure of it is another restart.
            self.recoveries.bring_back(id, role);
            self.build_next(id, now);
            return;
        }
        if late {
            self.leave_all_late(id, now);
            return;
        }
        // The replacement crashed in its `init`: a failure of its role, which
        // now also answers for the roles already brought back. What failed
        // before has been stopped with its group, and does not fail again.
        let taken = self.recoveries[&id].taken.clone();
        self.recoveries.replace(id, BTreeSet::from([role]), taken);
        self.recoveries.set_plan(id, Plan::Open);
        self.recoveries
            .set_phase(id, Phase::Waiting { granted: true });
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
                    Recovery::new(node, BTreeSet::new(), rest, Phase::Stopping),
                );
                let answered: Vec<_> = self.faults.answered_by(id).collect();
                for fault in answered {
                    if self.faults[&fault].role != role {
                        self.assign(fault, other);
                    }
                }
                let alone = BTreeSet::from([role]);
                self.recoveries.replace(id, alone.clone(), alone);
                self.build_next(other, now);
            } else {
                self.resume_waiting(node, now);
            }
            return;
        }
        let refused = self.recoveries.first(node, Stage::Refused).is_some();
        if refused || !self.charge(node, Some(role), now, now) {
            self.give_up(node, None, now);
            return;
        }
        self.recoveries.set_phase(id, Phase::Stopping);
        self.rule_out_all_failing(node);
        self.advance(node, now);
    }

    /// `id` answers no crash that the stop met, and a replacement failed in its
    /// `init`: what it has not brought back stays down.
    fn leave_all_late(&mut self, id: RecoveryId, now: u64) {
        let Recovery { node, taken, .. } = self.recoveries[&id].clone();
        let faults: Vec<_> = self.faults.answered_by(id).collect();
        for fault in faults {
            self.faults.release(fault);
            let role = self.faults[&fault].role;
            self.leave_late(node, role, Some((fault, Answer::Restart)));
        }
        // Its construction is over, and nothing is left for it to answer but
        // what still ends below a supervisor it replaced.
        self.recoveries
            .set_phase(id, Phase::Waiting { granted: true });
        self.finish(id, Outcome::Unrecovered);
        for role in taken {
            let slot = self.role(node, role);
            if slot.is_some_and(|slot| slot.state == State::Vacant) {
                self.leave_late(node, role, None);
            }
        }
        self.resume_waiting(node, now);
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
