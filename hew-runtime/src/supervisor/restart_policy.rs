use std::ffi::c_int;
pub const STRATEGY_ONE_FOR_ONE: c_int = 0;
pub const STRATEGY_ONE_FOR_ALL: c_int = 1;
pub const STRATEGY_REST_FOR_ONE: c_int = 2;
/// One stable child identity in the parent's declaration order.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RestartChildRole {
    Actor(u64),
    Supervisor { index: usize, identity: u64 },
}

impl RestartChildRole {
    pub(crate) fn identity(self) -> u64 {
        match self {
            Self::Actor(identity) | Self::Supervisor { identity, .. } => identity,
        }
    }
}

/// The stable roles currently occupying one supervisor declaration. Only
/// the roles still eligible to restart participate in group selection.
pub(crate) struct Declaration {
    pub(crate) set: bool,
    pub(crate) roles: Vec<RestartChildRole>,
}

impl Declaration {
    /// Take each role with whether it is spent. A spent role stays down, but
    /// its declaration keeps its position.
    pub(crate) fn new(
        set: bool,
        roles: impl IntoIterator<Item = (RestartChildRole, bool)>,
    ) -> Self {
        let roles = roles
            .into_iter()
            .filter_map(|(role, spent)| (!spent).then_some(role))
            .collect();
        Self { set, roles }
    }
}

pub(crate) fn choose_roles(
    declarations: &[Declaration],
    strategy: c_int,
    failed: RestartChildRole,
) -> Vec<RestartChildRole> {
    let Some(position) = declarations
        .iter()
        .position(|entry| entry.roles.contains(&failed))
    else {
        return Vec::new();
    };
    if declarations[position].set || strategy == STRATEGY_ONE_FOR_ONE {
        return vec![failed];
    }
    let selected = match strategy {
        STRATEGY_ONE_FOR_ALL => declarations,
        STRATEGY_REST_FOR_ONE => &declarations[position..],
        _ => return Vec::new(),
    };
    selected
        .iter()
        .flat_map(|entry| entry.roles.iter().copied())
        .collect()
}

/// Order `items` the way a supervisor stops them: the last started first.
/// `startup_order` lists stable identities in start order, the compiler's
/// declaration order adjusted by `wired_to`. A role it does not list, one
/// attached through the C ABI, counts as started before every listed one, in
/// identity order.
pub(crate) fn stop_order<T>(items: &mut [T], startup_order: &[u64], identity: impl Fn(&T) -> u64) {
    items.sort_by_cached_key(|item| {
        let identity = identity(item);
        let rank = startup_order.iter().position(|listed| *listed == identity);
        std::cmp::Reverse((rank, identity))
    });
}

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "../../../proofs/runtime_protocols/src/restart_policy_properties.rs"]
mod failure_properties;
