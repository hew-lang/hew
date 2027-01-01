//! The crashes yet to settle, found by their role, incarnation or restart.
//! Many can be open at once, so no event may look at each of them.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Index;

use super::{roles::look, FaultId, NodeId, Occupant, RecoveryId, RoleIx};

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct Fault {
    pub(super) node: NodeId,
    pub(super) role: RoleIx,
    /// The incarnation that crashed; none for one that never finished `init`.
    pub(super) occupant: Option<Occupant>,
    /// It crashed while a stop waited, which brings no restart of its own.
    pub(super) late: bool,
    /// The actor that crashed is `#[background]`.
    pub(super) background: bool,
    /// The restart answering it; none until its supervisor rules.
    pub(super) owner: Option<RecoveryId>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub(super) struct Faults {
    all: BTreeMap<FaultId, Fault>,
    /// Those a restart can still be opened for, by their role.
    unruled: BTreeSet<(NodeId, RoleIx, FaultId)>,
    owned: BTreeSet<(RecoveryId, FaultId)>,
    crashed: BTreeSet<(Occupant, FaultId)>,
}

const FIRST: FaultId = FaultId(std::num::NonZeroU64::MIN);
const LAST: FaultId = FaultId(std::num::NonZeroU64::MAX);

impl Faults {
    pub(super) fn contains(&self, fault: FaultId) -> bool {
        self.all.contains_key(&fault)
    }

    pub(super) fn walk(&self) -> impl Iterator<Item = (FaultId, &Fault)> {
        self.all.iter().map(|(id, fault)| {
            look();
            (*id, fault)
        })
    }

    /// Whether a crash of `role` waits for its supervisor to rule.
    pub(super) fn waits_for_ruling(&self, node: NodeId, role: RoleIx) -> bool {
        let ids = (node, role, FIRST)..=(node, role, LAST);
        self.unruled.range(ids).next().is_some()
    }

    /// The crashes that `recovery` answers.
    pub(super) fn answered_by(&self, recovery: RecoveryId) -> impl Iterator<Item = FaultId> + '_ {
        let ids = (recovery, FIRST)..=(recovery, LAST);
        self.owned.range(ids).map(|(_, fault)| {
            look();
            *fault
        })
    }

    /// The crash of `occupant` that is yet to settle.
    pub(super) fn of(&self, occupant: Occupant) -> Option<&Fault> {
        let ids = (occupant, FIRST)..=(occupant, LAST);
        let (_, fault) = self.crashed.range(ids).next()?;
        self.all.get(fault)
    }

    pub(super) fn insert(&mut self, id: FaultId, fault: Fault) {
        self.remove(id);
        match fault.owner {
            Some(owner) => self.owned.insert((owner, id)),
            None => !fault.late && self.unruled.insert((fault.node, fault.role, id)),
        };
        if let Some(occupant) = fault.occupant {
            self.crashed.insert((occupant, id));
        }
        self.all.insert(id, fault);
    }

    pub(super) fn remove(&mut self, id: FaultId) -> Option<Fault> {
        let fault = self.all.remove(&id)?;
        match fault.owner {
            Some(owner) => self.owned.remove(&(owner, id)),
            None => self.unruled.remove(&(fault.node, fault.role, id)),
        };
        if let Some(occupant) = fault.occupant {
            self.crashed.remove(&(occupant, id));
        }
        Some(fault)
    }

    /// No restart answers `id` any more.
    pub(super) fn release(&mut self, id: FaultId) {
        if let Some(fault) = self.remove(id) {
            self.insert(
                id,
                Fault {
                    owner: None,
                    ..fault
                },
            );
        }
    }

    /// `recovery` answers `id` from here on, for `role` of `node`.
    pub(super) fn assign(
        &mut self,
        id: FaultId,
        recovery: RecoveryId,
        (node, role): (NodeId, RoleIx),
    ) {
        if let Some(fault) = self.remove(id) {
            let fault = Fault {
                node,
                role,
                owner: Some(recovery),
                ..fault
            };
            self.insert(id, fault);
        }
    }
}

impl Index<&FaultId> for Faults {
    type Output = Fault;

    fn index(&self, id: &FaultId) -> &Fault {
        &self.all[id]
    }
}
