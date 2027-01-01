//! The restarts under way, found by their role, phase or delay. Many can run
//! at once, so no event may look at each of them.
//!
//! A role can be in several restarts at once, in any phase: with `rest_for_one`,
//! the restart of an earlier child takes the roles that the waiting restart of
//! a later one takes too. So whether a role comes back is worked out from all
//! its restarts, and can't be stored as one answer per role.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Index;

use super::{roles::look, ArmingId, NodeId, RoleIx};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RecoveryId(pub u64);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Phase {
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

/// A phase as far as a search tells them apart.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum Stage {
    Refused,
    Granted,
    /// Stopping or building. A supervisor carries out one restart at a time.
    Active,
    Delayed,
}

impl Phase {
    pub(super) fn stage(self) -> Stage {
        match self {
            Self::Waiting { granted: false } => Stage::Refused,
            Self::Waiting { granted: true } => Stage::Granted,
            Self::Stopping | Self::Building { .. } => Stage::Active,
            Self::Delayed { .. } => Stage::Delayed,
        }
    }
}

/// The roles a restart has yet to work through, the next one last, by their
/// place in start order. It passes over those that no longer apply.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) enum Plan {
    /// To be worked out, because the failures it answers changed.
    Open,
    Stops(Vec<(u32, RoleIx)>),
    Builds(Vec<(u32, RoleIx)>),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Recovery {
    pub node: NodeId,
    /// The roles whose failures it answers, and those it still has to bring
    /// back.
    pub(super) failed: BTreeSet<RoleIx>,
    pub taken: BTreeSet<RoleIx>,
    /// The roles it has brought back so far. They count as returning until
    /// the last one is.
    pub(super) back: BTreeSet<RoleIx>,
    pub phase: Phase,
    /// The role whose delay has passed, while the restart waits to begin.
    fired: Option<RoleIx>,
    pub(super) plan: Plan,
}

impl Recovery {
    pub(super) fn new(
        node: NodeId,
        failed: BTreeSet<RoleIx>,
        taken: BTreeSet<RoleIx>,
        phase: Phase,
    ) -> Self {
        Self {
            node,
            failed,
            taken,
            back: BTreeSet::new(),
            phase,
            fired: None,
            plan: Plan::Open,
        }
    }

    /// The role whose delay it waits out, also once that has passed but the
    /// restart has yet to begin.
    pub(super) fn delayed(&self) -> Option<RoleIx> {
        match self.phase {
            Phase::Delayed { role, .. } => Some(role),
            Phase::Waiting { granted: true } => self.fired,
            _ => None,
        }
    }

    fn roles(&self) -> BTreeSet<RoleIx> {
        let roles = self.failed.iter().chain(&self.taken).chain(&self.back);
        roles.copied().collect()
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub(super) struct Recoveries {
    all: BTreeMap<RecoveryId, Recovery>,
    /// Each role that a restart answers for, takes or has brought back.
    roles: BTreeSet<(NodeId, RoleIx, RecoveryId)>,
    stages: BTreeSet<(NodeId, Stage, RecoveryId)>,
    delays: BTreeMap<ArmingId, RecoveryId>,
    /// The roles that a restart has let go during this event.
    pub(super) released: BTreeSet<(NodeId, RoleIx)>,
}

impl Recoveries {
    pub(super) fn get(&self, id: RecoveryId) -> Option<&Recovery> {
        self.all.get(&id)
    }

    pub(super) fn contains(&self, id: RecoveryId) -> bool {
        self.all.contains_key(&id)
    }

    pub(super) fn walk(&self) -> impl Iterator<Item = (RecoveryId, &Recovery)> {
        self.all.iter().map(|(id, recovery)| {
            look();
            (*id, recovery)
        })
    }

    /// The restarts that have to do with `role`, the oldest first.
    pub(super) fn of(
        &self,
        node: NodeId,
        role: RoleIx,
    ) -> impl Iterator<Item = (RecoveryId, &Recovery)> {
        let ids = (node, role, RecoveryId(0))..=(node, role, RecoveryId(u64::MAX));
        self.roles.range(ids).map(|(_, _, id)| {
            look();
            (*id, &self.all[id])
        })
    }

    /// The oldest restart of `node` in `stage`.
    pub(super) fn first(&self, node: NodeId, stage: Stage) -> Option<RecoveryId> {
        let ids = (node, stage, RecoveryId(0))..=(node, stage, RecoveryId(u64::MAX));
        self.stages.range(ids).next().map(|(_, _, id)| *id)
    }

    /// The restart of `node` that waits out `arming`.
    pub(super) fn delayed_by(&self, node: NodeId, arming: ArmingId) -> Option<RecoveryId> {
        let id = *self.delays.get(&arming)?;
        (self[&id].node == node).then_some(id)
    }

    pub(super) fn insert(&mut self, id: RecoveryId, recovery: Recovery) {
        for role in recovery.roles() {
            self.roles.insert((recovery.node, role, id));
        }
        self.enter(id, recovery.node, recovery.phase);
        self.all.insert(id, recovery);
    }

    pub(super) fn remove(&mut self, id: RecoveryId) -> Option<Recovery> {
        let recovery = self.all.remove(&id)?;
        for role in recovery.roles() {
            self.release(id, recovery.node, role);
        }
        self.leave(id, recovery.node, recovery.phase);
        Some(recovery)
    }

    fn release(&mut self, id: RecoveryId, node: NodeId, role: RoleIx) {
        self.roles.remove(&(node, role, id));
        self.released.insert((node, role));
    }

    fn enter(&mut self, id: RecoveryId, node: NodeId, phase: Phase) {
        self.stages.insert((node, phase.stage(), id));
        if let Phase::Delayed { arming, .. } = phase {
            self.delays.insert(arming, id);
        }
    }

    fn leave(&mut self, id: RecoveryId, node: NodeId, phase: Phase) {
        self.stages.remove(&(node, phase.stage(), id));
        if let Phase::Delayed { arming, .. } = phase {
            self.delays.remove(&arming);
        }
    }

    pub(super) fn set_phase(&mut self, id: RecoveryId, phase: Phase) {
        let Some(recovery) = self.all.get_mut(&id) else {
            return;
        };
        let (node, was) = (recovery.node, recovery.phase);
        // The role stays known until the restart begins.
        recovery.fired = match (was, phase) {
            (Phase::Delayed { role, .. }, Phase::Waiting { .. }) => Some(role),
            _ => None,
        };
        recovery.phase = phase;
        self.leave(id, node, was);
        self.enter(id, node, phase);
    }

    pub(super) fn set_plan(&mut self, id: RecoveryId, plan: Plan) {
        if let Some(recovery) = self.all.get_mut(&id) {
            recovery.plan = plan;
        }
    }

    /// Pass over the next role in the plan of `id`.
    pub(super) fn skip(&mut self, id: RecoveryId) {
        if let Some(Plan::Stops(plan) | Plan::Builds(plan)) =
            self.all.get_mut(&id).map(|recovery| &mut recovery.plan)
        {
            plan.pop();
        }
    }

    /// `id` also answers for `failed` and takes `taken`.
    pub(super) fn extend(
        &mut self,
        id: RecoveryId,
        failed: BTreeSet<RoleIx>,
        taken: BTreeSet<RoleIx>,
    ) {
        if let Some(recovery) = self.all.get_mut(&id) {
            for role in failed.iter().chain(&taken) {
                self.roles.insert((recovery.node, *role, id));
            }
            recovery.failed.extend(failed);
            recovery.taken.extend(taken);
        }
    }

    /// `id` answers for `failed` and takes `taken`, and has brought back none.
    pub(super) fn replace(
        &mut self,
        id: RecoveryId,
        failed: BTreeSet<RoleIx>,
        taken: BTreeSet<RoleIx>,
    ) {
        let Some(recovery) = self.all.get_mut(&id) else {
            return;
        };
        let (node, before) = (recovery.node, recovery.roles());
        recovery.failed.clear();
        recovery.taken.clear();
        recovery.back.clear();
        for role in before {
            self.release(id, node, role);
        }
        self.extend(id, failed, taken);
    }

    /// `id` has brought `role` back.
    pub(super) fn bring_back(&mut self, id: RecoveryId, role: RoleIx) {
        if let Some(recovery) = self.all.get_mut(&id) {
            recovery.taken.remove(&role);
            recovery.back.insert(role);
            self.roles.insert((recovery.node, role, id));
        }
    }

    /// `id` neither answers for `role` nor takes it any more.
    pub(super) fn drop_failed(&mut self, id: RecoveryId, role: RoleIx) {
        if let Some(recovery) = self.all.get_mut(&id) {
            recovery.failed.remove(&role);
        }
        self.let_go(id, role);
    }

    /// `id` does not take `role` any more.
    pub(super) fn let_go(&mut self, id: RecoveryId, role: RoleIx) {
        if let Some(recovery) = self.all.get_mut(&id) {
            recovery.taken.remove(&role);
            if !recovery.failed.contains(&role) && !recovery.back.contains(&role) {
                let node = recovery.node;
                self.release(id, node, role);
            }
        }
    }
}

impl Index<&RecoveryId> for Recoveries {
    type Output = Recovery;

    fn index(&self, id: &RecoveryId) -> &Recovery {
        &self.all[id]
    }
}
