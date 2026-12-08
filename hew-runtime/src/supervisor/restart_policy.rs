use std::ffi::c_int;
pub const STRATEGY_ONE_FOR_ONE: c_int = 0;
pub const STRATEGY_ONE_FOR_ALL: c_int = 1;
pub const STRATEGY_REST_FOR_ONE: c_int = 2;
pub const STRATEGY_SIMPLE_ONE_FOR_ONE: c_int = 3;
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

pub(crate) fn choose_roles(
    roles: impl Iterator<Item = (RestartChildRole, bool)>,
    strategy: c_int,
    failed: RestartChildRole,
) -> Vec<RestartChildRole> {
    let mut roles: Vec<_> = roles
        .filter_map(|(role, spent)| (!spent).then_some(role))
        .collect();
    roles.sort_unstable_by_key(|role| role.identity());
    let selected: Vec<_> = roles
        .into_iter()
        .filter(|role| match strategy {
            STRATEGY_ONE_FOR_ONE | STRATEGY_SIMPLE_ONE_FOR_ONE => *role == failed,
            STRATEGY_ONE_FOR_ALL => true,
            STRATEGY_REST_FOR_ONE => role.identity() >= failed.identity(),
            _ => unreachable!("unknown supervisor restart strategy"),
        })
        .collect();
    if selected.contains(&failed) {
        selected
    } else {
        Vec::new()
    }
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
