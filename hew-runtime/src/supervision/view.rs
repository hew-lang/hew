//! How a role reads to a caller, worked out from the state (spec 5.10.1).

use super::{Forest, NodeId, Phase, RoleIx, State};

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
            }
        }
        match over {
            Some(Ruling::Live) => Ruling::Gone,
            Some(over) => over,
            None => own,
        }
    }

    /// Whether `role` still stands for `child`, or waits for its replacement.
    fn replaces(&self, parent: NodeId, role: RoleIx, child: NodeId) -> bool {
        self.role(parent, role).is_some_and(|slot| {
            slot.occupant
                .is_none_or(|held| held == super::Occupant::Supervisor(child))
        })
    }

    pub(super) fn own_ruling(&self, node: NodeId, role: RoleIx) -> Ruling {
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
    pub(super) fn is_returning(&self, node: NodeId, role: RoleIx) -> bool {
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
                && !fault.in_stop_hook
                && fault.role != role
                && self
                    .role(node, fault.role)
                    .is_some_and(|failed| failed.declared.returns.crashed)
                && self.selected(node, fault.role).contains(&role)
        })
    }
}
