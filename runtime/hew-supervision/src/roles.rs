//! The roles of one supervisor. A set can hold many thousands, so no event may
//! look at each of them: tests count every look.

use std::collections::{BTreeMap, BTreeSet};

use super::{Backoff, Declared, Occupant, RoleIx, State};

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct Role {
    pub(super) declared: Declared,
    pub(super) occupant: Option<Occupant>,
    pub(super) state: State,
}

/// The roles change only through these methods, which keep the members of each
/// set counted.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub(super) struct Roles {
    all: BTreeMap<RoleIx, Role>,
    /// Those outside a set, whose failure can take others along.
    own: BTreeSet<RoleIx>,
    /// The members of each set, by its declaration.
    sets: BTreeMap<u32, Members>,
}

/// The members of one set that have started and are not down for good.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub(super) struct Members {
    pub(super) up: usize,
    /// Those that end, or wait to come back.
    pub(super) away: BTreeSet<RoleIx>,
}

#[cfg(any(test, feature = "count-looks"))]
thread_local! {
    pub static LOOKS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// One more role, crash or restart was looked at.
pub(super) fn look() {
    #[cfg(any(test, feature = "count-looks"))]
    LOOKS.set(LOOKS.get() + 1);
}

impl Roles {
    pub(super) fn get(&self, role: RoleIx) -> Option<&Role> {
        look();
        self.all.get(&role)
    }

    /// Every role in order.
    pub(super) fn walk(&self) -> impl Iterator<Item = (RoleIx, &Role)> {
        self.all.iter().map(|(role, state)| {
            look();
            (*role, state)
        })
    }

    pub(super) fn own(&self) -> &BTreeSet<RoleIx> {
        &self.own
    }

    pub(super) fn members(&self, set: u32) -> Option<&Members> {
        self.sets.get(&set)
    }

    pub(super) fn declare(&mut self, role: RoleIx, declared: Declared) {
        if !declared.set {
            self.own.insert(role);
        }
        let vacant = Role {
            declared,
            occupant: None,
            state: State::Vacant,
        };
        self.all.insert(role, vacant);
    }

    pub(super) fn set_background(&mut self, role: RoleIx, background: bool) {
        if let Some(slot) = self.all.get_mut(&role) {
            slot.declared.background = background;
        }
    }

    pub(super) fn remove(&mut self, role: RoleIx) {
        self.set_state(role, State::Gone);
        self.all.remove(&role);
    }

    /// `role` holds `occupant`, which is up or `crashed` already.
    pub(super) fn install(&mut self, role: RoleIx, occupant: Occupant, crashed: bool, now: u64) {
        if let Some(slot) = self.all.get_mut(&role) {
            slot.occupant = Some(occupant);
            if let Some(backoff) = &mut slot.declared.backoff {
                backoff.installed = Some(now);
            }
        }
        let state = if crashed { State::Crashing } else { State::Up };
        self.set_state(role, state);
    }

    /// The occupant of `role` has ended.
    pub(super) fn vacate(&mut self, role: RoleIx) {
        if let Some(slot) = self.all.get_mut(&role) {
            slot.occupant = None;
        }
        self.set_state(role, State::Vacant);
    }

    pub(super) fn set_state(&mut self, role: RoleIx, state: State) {
        look();
        let Some(slot) = self.all.get_mut(&role) else {
            return;
        };
        let was = std::mem::replace(&mut slot.state, state);
        if !slot.declared.set {
            return;
        }
        let members = self.sets.entry(slot.declared.declaration).or_default();
        if was == State::Up {
            members.up -= 1;
        }
        match state {
            State::Up => {
                members.up += 1;
                members.away.remove(&role);
            }
            State::Gone => {
                members.away.remove(&role);
            }
            _ => {
                members.away.insert(role);
            }
        }
    }

    pub(super) fn backoff(&mut self, role: RoleIx) -> Option<&mut Backoff> {
        look();
        self.all.get_mut(&role)?.declared.backoff.as_mut()
    }
}
