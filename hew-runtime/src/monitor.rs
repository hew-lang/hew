//! Actor monitors implementation for unidirectional death notifications.
//!
//! In Erlang-style actor systems, monitors are unidirectional: when actor A
//! monitors actor B, if B dies, A receives a DOWN message but does NOT crash.
//! This module implements the monitor table and death notification logic.

use std::collections::HashMap;
use std::ffi::c_void;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::Arc;
#[cfg(test)]
use std::sync::Barrier;
#[cfg(test)]
use std::sync::LazyLock;
use std::sync::{Mutex, PoisonError};

use crate::actor::HewActor;
use crate::internal::types::HewActorState;
use crate::lifetime::live_actors::{pin_actor_by_id, pin_incarnation, ActorIncarnation};
use crate::lifetime::local_handles::{resolve_current_actor, HewLocalPidId};
use crate::lifetime::poison_safe::PoisonSafeRw;
#[cfg(test)]
use crate::mailbox;
use crate::mailbox_header::HewSysMsg;
#[cfg(not(target_arch = "wasm32"))]
use crate::node_identity::{Location, NodeId};

/// Number of shards for monitor table to reduce contention.
const MONITOR_SHARDS: usize = 16;

/// Entry in the monitor table.
#[derive(Debug, Clone)]
struct MonitorEntry {
    /// Unique reference ID for this monitor (for demonitor).
    ref_id: u64,
}

/// Shard in the monitor table.
#[derive(Debug)]
struct MonitorShard {
    /// Maps `monitored_actor_id` -> Vec of monitors watching that actor.
    monitors: HashMap<u64, Vec<MonitorEntry>>,
    /// Maps `ref_id` -> monitored actor id for O(1) local-index cleanup.
    ref_to_monitor: HashMap<u64, u64>,
    /// Tracks actors whose terminal monitor sweep has already completed.
    terminal_reasons: HashMap<u64, TerminalMonitorReason>,
}

/// How one local actor ended: the record a late monitor answers with, and the
/// crash a late link reports.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct TerminalMonitorReason {
    pub(crate) state: i32,
    pub(crate) crash_kind: u32,
    pub(crate) end: crate::internal::types::ActorEndReason,
    /// The crash code a linked actor fails with; zero for a clean end.
    pub(crate) code: i32,
}

impl TerminalMonitorReason {
    /// Record an end. Only a crash carries a code and the kind it projects to.
    pub(crate) fn new(end: crate::internal::types::ActorEndReason, code: i32) -> Self {
        if end == crate::internal::types::ActorEndReason::Crashed {
            Self {
                state: HewActorState::Crashed as i32,
                crash_kind: crate::internal::types::CrashKind::tag_from_error_code(code)
                    .cast_unsigned(),
                end,
                code,
            }
        } else {
            Self {
                state: HewActorState::Stopped as i32,
                crash_kind: 0,
                end,
                code: 0,
            }
        }
    }

    /// The end of an actor that stopped without a recorded cause.
    pub(crate) fn stopped() -> Self {
        Self::new(crate::internal::types::ActorEndReason::Stopped, 0)
    }

    /// The code a link reports for this end, or `None` for a clean end, which
    /// links do not report (spec 5.7.1).
    pub(crate) fn link_crash(self) -> Option<i32> {
        (self.end == crate::internal::types::ActorEndReason::Crashed).then_some(self.code)
    }
}

/// How `actor` ended, once that is settled. An actor in a terminal state may
/// still be cleaning up, and a fault there ends it as a crash. Its observers are
/// told after this is settled, under their shard's lock, so one that finds
/// nothing here and registers under that lock is told too.
fn settled_end(actor: &HewActor) -> Option<TerminalMonitorReason> {
    let state = terminal_monitor_reason(actor.actor_state.load(Ordering::Acquire))?;
    if let Some(completion) = actor.native_completion() {
        return completion.end();
    }
    // SAFETY: the caller keeps the actor live, and its mailbox is null or live.
    let terminated = unsafe { crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast()) };
    Some(TerminalMonitorReason::new(
        crate::internal::types::ActorEndReason::from_terminal(state, terminated),
        actor.error_code.load(Ordering::Acquire),
    ))
}

/// The recorded end of `actor_id` while its identity can still be named.
pub(crate) fn recorded_end(actor_id: u64) -> Option<TerminalMonitorReason> {
    monitor_state_opt()?.table[get_shard_index(actor_id)]
        .access(|shard| shard.terminal_reasons.get(&actor_id).copied())
}

/// Terminal causes have the same lifetime as their actor identities: drop the
/// cause of an identity that has just been reclaimed. A terminal publication
/// checks the identity under the same shard, so one that saw it live is undone
/// here and a later one records nothing.
pub(crate) fn forget_actor_terminal(actor_id: u64) {
    if let Some(state) = monitor_state_opt() {
        state.table[get_shard_index(actor_id)].access(|shard| {
            shard.terminal_reasons.remove(&actor_id);
        });
    }
}

/// Per-runtime actor-monitor state: the sharded monitor table plus the
/// reference-id counter for entries in that table.
///
/// Was the process-global `MONITOR_TABLE` plus `MONITOR_REF_COUNTER`. Each
/// runtime now owns its own shards as `RuntimeInner.monitors`, resolved through
/// [`monitor_state`], so two runtimes can monitor identical actor ids without
/// sharing entries or DOWN delivery.
pub(crate) struct MonitorState {
    table: [PoisonSafeRw<MonitorShard>; MONITOR_SHARDS],
    /// Sole watcher-side observation authority for local/remote monitors and links.
    observations: Arc<Mutex<HashMap<u64, ObservationEntry>>>,
    /// Target-side remote registrations and watcher accounting.
    #[cfg(not(target_arch = "wasm32"))]
    remote: remote::RemoteMonitorState,
    ref_counter: AtomicU64,
    ref_exhausted: AtomicBool,
}

/// What one watcher-side observation does when its target terminates.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum WatcherAction {
    Monitor {
        watcher_actor_id: u64,
    },
    #[cfg(not(target_arch = "wasm32"))]
    Link {
        local_actor_id: u64,
        policy_tag: u8,
    },
}

impl WatcherAction {
    fn belongs_to(self, actor_id: u64) -> bool {
        match self {
            Self::Monitor { watcher_actor_id } => watcher_actor_id == actor_id,
            #[cfg(not(target_arch = "wasm32"))]
            Self::Link { local_actor_id, .. } => local_actor_id == actor_id,
        }
    }
}

/// Target identity for one observation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ObservationTarget {
    Local(u64),
    #[cfg(not(target_arch = "wasm32"))]
    Remote(Location),
}

#[derive(Debug, Clone)]
struct ObservationEntry {
    #[cfg(not(target_arch = "wasm32"))]
    remote: remote::ObservationRemote,
    target: ObservationTarget,
    action: WatcherAction,
}

impl MonitorState {
    /// Construct an empty monitor table for a fresh runtime.
    pub(crate) fn new() -> Self {
        Self {
            table: std::array::from_fn(|_| {
                PoisonSafeRw::new(MonitorShard {
                    monitors: HashMap::new(),
                    ref_to_monitor: HashMap::new(),
                    terminal_reasons: HashMap::new(),
                })
            }),
            observations: Arc::new(Mutex::new(HashMap::new())),
            #[cfg(not(target_arch = "wasm32"))]
            remote: remote::RemoteMonitorState::new(),
            ref_counter: AtomicU64::new(1),
            ref_exhausted: AtomicBool::new(false),
        }
    }

    /// Allocate one non-zero observation id without wrap or reuse.
    pub(crate) fn next_observation_id(&self) -> Option<u64> {
        loop {
            if self.ref_exhausted.load(Ordering::Acquire) {
                return None;
            }
            let current = self.ref_counter.load(Ordering::Relaxed);
            if current == u64::MAX {
                return self
                    .ref_exhausted
                    .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
                    .ok()
                    .map(|_| current);
            }
            if self
                .ref_counter
                .compare_exchange_weak(current, current + 1, Ordering::Relaxed, Ordering::Relaxed)
                .is_ok()
            {
                return Some(current);
            }
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod remote {
    use super::{
        deliver_down_message, get_shard_index, settled_end, ActorIncarnation, Arc, AtomicBool,
        AtomicU64, DownReason, HashMap, HewActor, HewDownMessage, HewNotificationTarget, Location,
        MonitorState, Mutex, NodeId, ObservationEntry, ObservationTarget, Ordering, PoisonError,
        TerminalMonitorReason, WatcherAction, DOWN_REASON_LOCAL_SHUTDOWN, DOWN_REASON_MONITOR_LOST,
        DOWN_TARGET_REMOTE, DOWN_TARGET_REMOTE_ROLE,
    };

    use std::collections::VecDeque;

    pub(super) struct RemoteMonitorState {
        remote_targets: Mutex<HashMap<u64, Vec<RemoteWatcher>>>,
        remote_watchers_registered_total: AtomicU64,
        /// Publications whose connection dropped while the peer is only
        /// suspected. Their observations wait for the peer to come back at the
        /// same session or to be declared gone (HEW-DIST-SPEC §9).
        held: Mutex<Vec<HeldOwner>>,
        /// Whether this runtime ever linked across nodes, so that an actor's
        /// end looks for such links only where there can be one.
        linked: AtomicBool,
        ended_links: Mutex<VecDeque<EndedLink>>,
    }

    /// How many ended links a runtime remembers. A peer that asks for an older
    /// one ends it as unreachable.
    const ENDED_LINK_LIMIT: usize = 1024;

    /// This end of a cross-node link that ended or was unlinked. The notice to
    /// the peer can be lost with the connection, and the peer then registers
    /// its end again.
    #[derive(Debug)]
    struct EndedLink {
        id: u64,
        policy_tag: u8,
        peer: Location,
        authority: ObservationAuthority,
        end: TerminalMonitorReason,
    }

    impl RemoteMonitorState {
        pub(super) fn new() -> Self {
            Self {
                remote_targets: Mutex::new(HashMap::new()),
                remote_watchers_registered_total: AtomicU64::new(0),
                held: Mutex::new(Vec::new()),
                linked: AtomicBool::new(false),
                ended_links: Mutex::new(VecDeque::new()),
            }
        }

        fn remember_ended_link(
            &self,
            id: u64,
            entry: &ObservationEntry,
            end: TerminalMonitorReason,
        ) {
            let (
                ObservationTarget::Remote(peer),
                WatcherAction::Link { policy_tag, .. },
                Some(authority),
            ) = (entry.target, entry.action, entry.remote.authority)
            else {
                return;
            };
            let mut ended = crate::util::MutexExt::lock_or_recover(&self.ended_links);
            if ended.len() >= ENDED_LINK_LIMIT {
                ended.pop_front();
            }
            ended.push_back(EndedLink {
                id,
                policy_tag,
                peer,
                authority,
                end,
            });
        }
    }

    /// One dropped publication of a peer session that has not been ruled on.
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    struct HeldOwner {
        node: NodeId,
        session: u32,
        publication: u64,
    }

    impl HeldOwner {
        /// Remove every held publication of one peer session from `held`,
        /// returning them.
        fn take_session(held: &mut Vec<Self>, node: NodeId, session: u32) -> Vec<u64> {
            let mut taken = Vec::new();
            held.retain(|owner| {
                let matches = owner.node == node && owner.session == session;
                if matches {
                    taken.push(owner.publication);
                }
                !matches
            });
            taken
        }

        fn covers(held: &[Self], target: Location, publication: u64) -> bool {
            held.iter().any(|owner| {
                owner.node == target.node()
                    && owner.session == target.incarnation()
                    && owner.publication == publication
            })
        }
    }

    /// A held observation rebound to a new publication of its peer session,
    /// to be registered with the peer again.
    #[derive(Debug, Clone, Copy)]
    pub(crate) struct ResumedObservation {
        pub(crate) ref_id: u64,
        pub(crate) target: Location,
        pub(crate) authority: ObservationAuthority,
        /// `Some(policy)` for a link, `None` for a monitor.
        pub(crate) link_policy: Option<u8>,
        /// The peer's own observation of the other end of a link.
        pub(crate) peer_ref: u64,
        /// The local watcher (monitor) or linked actor (link).
        pub(crate) local_actor_id: u64,
    }

    #[derive(Debug, Clone)]
    pub(super) struct ObservationRemote {
        pub(super) authority: Option<ObservationAuthority>,
        pub(super) completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
        /// For a link, the id of the peer's observation of this end, which a
        /// resumed registration names to the peer.
        pub(super) peer_ref: u64,
        /// Keeps the grant that a resumed registration names to the peer.
        pub(super) grant: Option<crate::hew_node::lookup::GrantHold>,
    }

    impl ObservationRemote {
        pub(super) const EMPTY: Self = Self {
            authority: None,
            completion: None,
            peer_ref: 0,
            grant: None,
        };
    }

    #[derive(Debug, Clone, Copy)]
    pub(crate) struct ObservationAuthority {
        pub(crate) grant: u64,
        pub(crate) publication: u64,
        pub(crate) watcher: Location,
    }

    /// A claimed remote monitor terminal action.
    #[derive(Debug, Clone)]
    pub(crate) struct MonitorDown {
        pub(crate) completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
        pub monitor_id: u64,
        pub watcher_actor_id: u64,
        pub target: Location,
    }

    /// A claimed cross-node link terminal action.
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub(crate) struct LinkDown {
        pub local_actor_id: u64,
        pub target: Location,
        pub reason: i32,
        pub end_reason: u32,
        pub crash_kind: i32,
        pub policy_tag: u8,
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    struct RemoteWatcher {
        destination: Location,
        publication: Option<u64>,
        reciprocal_ref: u64,
        watcher: Location,
        ref_id: u64,
        is_link: bool,
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub(crate) struct RemoteWatcherTarget {
        pub(crate) destination: Location,
        pub(crate) publication: Option<u64>,
        pub watcher: Location,
        pub ref_id: u64,
        pub is_link: bool,
    }

    /// Snapshot for one late remote subscription. Diagnostic ownership stays with
    /// the pinned actor completion, never the scalar terminal-history table.
    #[derive(Debug, Clone, PartialEq, Eq)]
    pub(crate) struct RemoteTerminal {
        pub(crate) reason: TerminalMonitorReason,
        pub(crate) close_fault: Option<(i32, String)>,
    }

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub(crate) enum RemoteWatcherSetup {
        Registered,
        Terminal(RemoteTerminal),
        Refused,
        TargetGone,
    }

    pub(super) fn demonitor_observation(entry: &ObservationEntry, ref_id: u64, target: Location) {
        let Some(hooks) = crate::node_hooks::get() else {
            return;
        };
        if let Some(authority) = entry.remote.authority {
            (hooks.cleanup)(target, authority, ref_id, false);
        } else if let WatcherAction::Monitor { watcher_actor_id } = entry.action {
            (hooks.demonitor)(ref_id, target, watcher_actor_id);
        }
    }

    impl MonitorState {
        #[cfg(test)]
        pub(crate) fn register_remote_monitor(
            &self,
            target: Location,
            watcher_actor_id: u64,
        ) -> Option<u64> {
            self.register_remote_observation(target, WatcherAction::Monitor { watcher_actor_id })
        }

        #[cfg(test)]
        pub(crate) fn register_link_watcher(
            &self,
            target: Location,
            local_actor_id: u64,
            policy_tag: u8,
        ) -> Option<u64> {
            let monitor_id = self.next_observation_id()?;
            self.register_link_watcher_with_id(monitor_id, target, local_actor_id, policy_tag);
            Some(monitor_id)
        }

        #[cfg(test)]
        pub(crate) fn register_link_watcher_with_id(
            &self,
            monitor_id: u64,
            target: Location,
            local_actor_id: u64,
            policy_tag: u8,
        ) {
            self.insert_remote_observation(
                monitor_id,
                target,
                WatcherAction::Link {
                    local_actor_id,
                    policy_tag,
                },
            );
        }

        #[cfg(test)]
        fn register_remote_observation(
            &self,
            target: Location,
            action: WatcherAction,
        ) -> Option<u64> {
            let monitor_id = self.next_observation_id()?;
            self.insert_remote_observation(monitor_id, target, action);
            Some(monitor_id)
        }

        #[cfg(test)]
        fn insert_remote_observation(
            &self,
            monitor_id: u64,
            target: Location,
            action: WatcherAction,
        ) {
            self.observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .insert(
                    monitor_id,
                    ObservationEntry {
                        remote: ObservationRemote::EMPTY,
                        target: ObservationTarget::Remote(target),
                        action,
                    },
                );
        }

        /// Remove one setup-time remote observation without sending a demonitor.
        pub(crate) fn remove_remote_observation(&self, monitor_id: u64) -> Option<Location> {
            let mut observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let entry = observations.get(&monitor_id).cloned()?;
            let ObservationTarget::Remote(target) = entry.target else {
                return None;
            };
            observations.remove(&monitor_id);
            drop(observations);
            if let (WatcherAction::Link { local_actor_id, .. }, Some(authority)) =
                (entry.action, entry.remote.authority)
            {
                self.remove_reciprocal_target(
                    local_actor_id,
                    target,
                    monitor_id,
                    authority.publication,
                );
            }
            Some(target)
        }

        fn remove_reciprocal_target(
            &self,
            actor: u64,
            target: Location,
            id: u64,
            publication: u64,
        ) {
            let mut targets = crate::util::MutexExt::lock_or_recover(&self.remote.remote_targets);
            let actor = crate::pid::hew_pid_serial(actor);
            if let Some(watchers) = targets.get_mut(&actor) {
                watchers.retain(|watcher| {
                    !(watcher.watcher == target
                        && watcher.reciprocal_ref == id
                        && watcher.publication == Some(publication))
                });
                if watchers.is_empty() {
                    targets.remove(&actor);
                }
            }
        }

        pub(crate) fn insert_admitted_observation(
            &self,
            id: u64,
            target: Location,
            action: WatcherAction,
            authority: ObservationAuthority,
            completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
        ) {
            if matches!(action, WatcherAction::Link { .. }) {
                self.remote.linked.store(true, Ordering::Release);
            }
            crate::util::MutexExt::lock_or_recover(&*self.observations).insert(
                id,
                ObservationEntry {
                    remote: ObservationRemote {
                        authority: Some(authority),
                        completion,
                        peer_ref: 0,
                        grant: None,
                    },
                    target: ObservationTarget::Remote(target),
                    action,
                },
            );
        }

        /// A reciprocal request can only complete the exact link this caller began.
        #[cfg(test)]
        pub(crate) fn permits_reciprocal(
            &self,
            payload: &crate::envelope::LinkReqPayload,
            publication: u64,
        ) -> bool {
            let entries = crate::util::MutexExt::lock_or_recover(&*self.observations);
            self.reciprocal_matches(&entries, payload, publication)
        }

        /// Remember how `actor`'s cross-node links ended.
        pub(super) fn remember_link_ends(&self, actor: u64, end: TerminalMonitorReason) {
            if !self.remote.linked.load(Ordering::Acquire) {
                return;
            }
            let entries = crate::util::MutexExt::lock_or_recover(&*self.observations);
            for (&id, entry) in entries.iter() {
                if entry.action.belongs_to(actor) {
                    self.remote.remember_ended_link(id, entry, end);
                }
            }
        }

        /// How this end of the link that `payload` registers again ended, if it
        /// did. The peer proves its link with the same facts as for a live one.
        pub(crate) fn ended_link(
            &self,
            payload: &crate::envelope::LinkReqPayload,
        ) -> Option<RemoteTerminal> {
            crate::util::MutexExt::lock_or_recover(&self.remote.ended_links)
                .iter()
                .find(|link| {
                    link.id == payload.reciprocal_ref
                        && link.policy_tag == payload.policy_tag
                        && link.peer == payload.linker
                        && link.authority.grant == payload.grant_id
                        && link.authority.watcher == payload.target
                })
                .map(|link| RemoteTerminal {
                    reason: link.end,
                    close_fault: None,
                })
        }

        /// A held publication of the same peer session also matches: the peer
        /// may register again before this node has rebound the link.
        fn reciprocal_matches(
            &self,
            entries: &HashMap<u64, ObservationEntry>,
            payload: &crate::envelope::LinkReqPayload,
            publication: u64,
        ) -> bool {
            entries.get(&payload.reciprocal_ref).is_some_and(|entry| {
                matches!(entry.action, WatcherAction::Link { policy_tag, .. } if policy_tag == payload.policy_tag)
                    && entry.target == ObservationTarget::Remote(payload.linker)
                    && entry.remote.authority.is_some_and(|auth| {
                        auth.grant == payload.grant_id
                            && auth.watcher == payload.target
                            && (auth.publication == publication
                                || self.is_held(payload.linker, auth.publication))
                    })
            })
        }

        fn is_held(&self, target: Location, publication: u64) -> bool {
            HeldOwner::covers(
                &crate::util::MutexExt::lock_or_recover(&self.remote.held),
                target,
                publication,
            )
        }

        /// A check, for any thread, of whether this node still holds the
        /// observation. A close removes it.
        pub(crate) fn observation_check(&self, id: u64) -> impl Fn() -> bool + Send + 'static {
            let observations = Arc::clone(&self.observations);
            move || crate::util::MutexExt::lock_or_recover(&*observations).contains_key(&id)
        }

        /// Keep the grant an observation was made under for as long as it lasts.
        pub(crate) fn hold_grant(
            &self,
            id: u64,
            grant: Option<crate::hew_node::lookup::GrantHold>,
        ) {
            if let Some(entry) =
                crate::util::MutexExt::lock_or_recover(&*self.observations).get_mut(&id)
            {
                entry.remote.grant = grant;
            }
        }

        /// Record the peer's observation id for the other end of a link.
        pub(crate) fn set_peer_ref(&self, id: u64, peer_ref: u64) {
            if let Some(entry) =
                crate::util::MutexExt::lock_or_recover(&*self.observations).get_mut(&id)
            {
                entry.remote.peer_ref = peer_ref;
            }
        }

        /// Hold the observations one dropped publication owns until the peer
        /// session is ruled on: it comes back, or it is declared gone.
        pub(crate) fn hold_owner(&self, node: NodeId, session: u32, publication: u64) {
            let mut held = crate::util::MutexExt::lock_or_recover(&self.remote.held);
            let owner = HeldOwner {
                node,
                session,
                publication,
            };
            if !held.contains(&owner) {
                held.push(owner);
            }
        }

        /// Release every held publication of one peer session, returning them
        /// so their observations can be settled.
        pub(crate) fn take_held_owner(&self, node: NodeId, session: u32) -> Vec<u64> {
            let mut held = crate::util::MutexExt::lock_or_recover(&self.remote.held);
            HeldOwner::take_session(&mut held, node, session)
        }

        /// Release every held publication of `node` from a session other than
        /// `session`: a new session means the old one has ended.
        pub(crate) fn take_held_other_sessions(
            &self,
            node: NodeId,
            session: u32,
        ) -> Vec<(u32, u64)> {
            let mut held = crate::util::MutexExt::lock_or_recover(&self.remote.held);
            let mut taken = Vec::new();
            held.retain(|owner| {
                let matches = owner.node == node && owner.session != session;
                if matches {
                    taken.push((owner.session, owner.publication));
                }
                !matches
            });
            taken
        }

        /// The peer session came back on `publication`: rebind every held
        /// observation to it and return them to be registered with the peer
        /// again. A publication that is itself held has dropped already, so
        /// nothing moves to it: everything stays held for the connection
        /// that publishes the session next.
        pub(crate) fn resume_held_owner(
            &self,
            node: NodeId,
            session: u32,
            publication: u64,
        ) -> Vec<ResumedObservation> {
            let mut entries = crate::util::MutexExt::lock_or_recover(&*self.observations);
            let held = {
                let mut held = crate::util::MutexExt::lock_or_recover(&self.remote.held);
                let target = HeldOwner {
                    node,
                    session,
                    publication,
                };
                if held.contains(&target) {
                    return Vec::new();
                }
                HeldOwner::take_session(&mut held, node, session)
            };
            if held.is_empty() {
                return Vec::new();
            }
            let mut resumed = Vec::new();
            for (&ref_id, entry) in entries.iter_mut() {
                let ObservationTarget::Remote(target) = entry.target else {
                    continue;
                };
                let Some(authority) = entry.remote.authority.as_mut() else {
                    continue;
                };
                if target.node() != node
                    || target.incarnation() != session
                    || !held.contains(&authority.publication)
                {
                    continue;
                }
                authority.publication = publication;
                resumed.push(ResumedObservation {
                    ref_id,
                    target,
                    authority: *authority,
                    link_policy: match entry.action {
                        WatcherAction::Link { policy_tag, .. } => Some(policy_tag),
                        WatcherAction::Monitor { .. } => None,
                    },
                    peer_ref: entry.remote.peer_ref,
                    local_actor_id: match entry.action {
                        WatcherAction::Link { local_actor_id, .. } => local_actor_id,
                        WatcherAction::Monitor { watcher_actor_id } => watcher_actor_id,
                    },
                });
            }
            resumed
        }

        pub(crate) fn remove_imported_links(
            &self,
            actor: u64,
            target: Location,
        ) -> Vec<(u64, ObservationAuthority)> {
            let mut entries = crate::util::MutexExt::lock_or_recover(&*self.observations);
            let selected: Vec<_> = entries
                .iter()
                .filter_map(|(&id, entry)| {
                    (entry.target == ObservationTarget::Remote(target)
                        && matches!(
                            entry.action,
                            WatcherAction::Link { local_actor_id, .. } if local_actor_id == actor
                        ))
                    .then(|| entry.remote.authority.map(|auth| (id, auth)))
                    .flatten()
                })
                .collect();
            let mut grants = Vec::new();
            for (id, _) in &selected {
                if let Some(mut entry) = entries.remove(id) {
                    grants.extend(entry.remote.grant.take());
                    // To the peer an unlinked end is one that ended cleanly.
                    self.remote
                        .remember_ended_link(*id, &entry, TerminalMonitorReason::stopped());
                }
            }
            crate::link::cancel_remote_exits(actor, target);
            drop(entries);
            for (id, authority) in &selected {
                self.remove_reciprocal_target(actor, target, *id, authority.publication);
            }
            for grant in grants {
                grant.release();
            }
            selected
        }

        pub(crate) fn enqueue_terminal(
            &self,
            down: MonitorDown,
            crash_kind: u32,
            end_reason: u8,
            close_fault: Option<(i32, String)>,
        ) {
            if let Some(completion) = down.completion {
                // The original crash stays on its owning node. Only a distinct
                // cleanup fault transfers to this completion observer.
                completion.finish_remote(close_fault);
            } else {
                self.enqueue_down(
                    down.watcher_actor_id,
                    down.monitor_id,
                    down.target,
                    crash_kind,
                    end_reason,
                );
            }
        }

        pub(crate) fn sole_remote_monitor_for_watcher(&self, watcher_actor_id: u64) -> Option<u64> {
            let observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let mut matches = observations.iter().filter_map(|(monitor_id, entry)| {
                matches!(
                    entry.action,
                    WatcherAction::Monitor {
                        watcher_actor_id: entry_watcher
                    } if entry_watcher == watcher_actor_id
                )
                .then_some(*monitor_id)
            });
            let monitor_id = matches.next()?;
            matches.next().is_none().then_some(monitor_id)
        }

        pub(crate) fn deliver_monitor_to_ref(
            &self,
            monitor_id: u64,
            target: Location,
        ) -> Option<MonitorDown> {
            let mut observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let entry = observations.get(&monitor_id).cloned()?;
            match (entry.target, entry.action) {
                (
                    ObservationTarget::Remote(entry_target),
                    WatcherAction::Monitor { watcher_actor_id },
                ) if entry_target == target => {
                    observations.remove(&monitor_id);
                    Some(MonitorDown {
                        completion: entry.remote.completion,
                        monitor_id,
                        watcher_actor_id,
                        target,
                    })
                }
                _ => None,
            }
        }

        pub(crate) fn deliver_link_down_to_ref(
            &self,
            monitor_id: u64,
            target: Location,
            reason: i32,
            end_reason: u32,
            crash_kind: i32,
        ) -> Option<LinkDown> {
            let mut observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let entry = observations.get(&monitor_id).cloned()?;
            match (entry.target, entry.action) {
                (
                    ObservationTarget::Remote(entry_target),
                    WatcherAction::Link {
                        local_actor_id,
                        policy_tag,
                    },
                ) if entry_target == target => {
                    observations.remove(&monitor_id);
                    let down = LinkDown {
                        local_actor_id,
                        target,
                        reason,
                        end_reason,
                        crash_kind,
                        policy_tag,
                    };
                    crate::link::expect_cross_node_exit(&down);
                    Some(down)
                }
                _ => None,
            }
        }

        pub(crate) fn take_monitor_downs_for_owner(
            &self,
            remote_node: NodeId,
            session_incarnation: u32,
            publication: u64,
        ) -> Vec<MonitorDown> {
            self.take_monitor_downs_matching(|target, authority| {
                target.node() == remote_node
                    && target.incarnation() == session_incarnation
                    && authority.is_some_and(|authority| authority.publication == publication)
            })
        }

        pub(crate) fn drain_remote_observations_for_shutdown(&self) {
            for down in self.take_monitor_downs_matching(|_, _| true) {
                self.enqueue_shutdown(down);
            }
            for down in self.take_link_downs_matching(DownReason::LocalShutdown, |_, _| true) {
                crate::link::deliver_cross_node_link_exit(
                    down.local_actor_id,
                    down.target,
                    down.reason,
                    down.end_reason,
                    down.policy_tag,
                    down.crash_kind,
                );
            }
        }

        fn take_monitor_downs_matching(
            &self,
            matches: impl Fn(Location, Option<ObservationAuthority>) -> bool,
        ) -> Vec<MonitorDown> {
            let mut observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let ids: Vec<_> = observations
                .iter()
                .filter_map(|(&monitor_id, entry)| match (entry.target, entry.action) {
                    (
                        ObservationTarget::Remote(target),
                        WatcherAction::Monitor { watcher_actor_id },
                    ) if matches(target, entry.remote.authority) => Some((
                        monitor_id,
                        watcher_actor_id,
                        target,
                        entry.remote.completion.clone(),
                    )),
                    _ => None,
                })
                .collect();
            for (monitor_id, _, _, _) in &ids {
                observations.remove(monitor_id);
            }
            ids.into_iter()
                .map(
                    |(monitor_id, watcher_actor_id, target, completion)| MonitorDown {
                        completion,
                        monitor_id,
                        watcher_actor_id,
                        target,
                    },
                )
                .collect()
        }

        pub(crate) fn take_link_downs_for_owner(
            &self,
            remote_node: NodeId,
            session_incarnation: u32,
            publication: u64,
        ) -> Vec<LinkDown> {
            self.take_link_downs_matching(DownReason::MonitorLost, |target, authority| {
                target.node() == remote_node
                    && target.incarnation() == session_incarnation
                    && authority.is_some_and(|authority| authority.publication == publication)
            })
        }

        fn take_link_downs_matching(
            &self,
            end_reason: DownReason,
            matches: impl Fn(Location, Option<ObservationAuthority>) -> bool,
        ) -> Vec<LinkDown> {
            let mut observations = self
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let ids: Vec<_> = observations
                .iter()
                .filter_map(|(&monitor_id, entry)| match (entry.target, entry.action) {
                    (
                        ObservationTarget::Remote(target),
                        WatcherAction::Link {
                            local_actor_id,
                            policy_tag,
                        },
                    ) if matches(target, entry.remote.authority) => Some((
                        monitor_id,
                        LinkDown {
                            local_actor_id,
                            target,
                            reason: 0,
                            end_reason: end_reason as u32,
                            crash_kind: crate::internal::types::CrashKind::PartitionDetected.tag(),
                            policy_tag,
                        },
                    )),
                    _ => None,
                })
                .collect();
            for (monitor_id, down) in &ids {
                observations.remove(monitor_id);
                crate::link::expect_cross_node_exit(down);
            }
            ids.into_iter().map(|(_, down)| down).collect()
        }

        #[allow(
            clippy::too_many_arguments,
            reason = "registration binds selected worker, semantic destination and authenticated publication"
        )]
        pub(crate) fn register_admitted_watcher(
            &self,
            actor: ActorIncarnation,
            destination: Location,
            watcher: Location,
            id: u64,
            link: bool,
            publication: u64,
            reciprocal_ref: u64,
        ) -> RemoteWatcherSetup {
            self.register_remote_watcher_kind(
                actor,
                RemoteWatcher {
                    destination,
                    watcher,
                    ref_id: id,
                    is_link: link,
                    publication: Some(publication),
                    reciprocal_ref,
                },
                None,
            )
        }

        pub(crate) fn register_reciprocal_watcher(
            &self,
            actor: ActorIncarnation,
            payload: &crate::envelope::LinkReqPayload,
            publication: u64,
        ) -> RemoteWatcherSetup {
            let setup = self.register_remote_watcher_kind(
                actor,
                RemoteWatcher {
                    destination: payload.target,
                    watcher: payload.linker,
                    ref_id: payload.ref_id,
                    is_link: true,
                    publication: Some(publication),
                    reciprocal_ref: payload.reciprocal_ref,
                },
                Some(payload),
            );
            if setup == RemoteWatcherSetup::Registered {
                // The link's own end learns the peer's observation of it, so a
                // dropped connection can register the pair again.
                self.set_peer_ref(payload.reciprocal_ref, payload.ref_id);
            }
            setup
        }

        pub(crate) fn retract_admitted_watcher(
            &self,
            destination: Location,
            watcher: Location,
            id: u64,
            publication: u64,
        ) {
            let reverse = {
                let mut targets =
                    crate::util::MutexExt::lock_or_recover(&self.remote.remote_targets);
                let mut reverse = Vec::new();
                targets.retain(|_, entries| {
                    entries.retain(|entry| {
                        let matches = entry.destination == destination
                            && entry.watcher == watcher
                            && entry.ref_id == id
                            && entry.publication == Some(publication);
                        if matches && entry.reciprocal_ref != 0 {
                            reverse.push(entry.reciprocal_ref);
                        }
                        !matches
                    });
                    !entries.is_empty()
                });
                reverse
            };
            for reference in reverse {
                self.remove_remote_observation(reference);
            }
        }

        pub(crate) fn permits_terminal(&self, id: u64, target: Location, publication: u64) -> bool {
            crate::util::MutexExt::lock_or_recover(&*self.observations)
                .get(&id)
                .is_some_and(|entry| {
                    entry.target == ObservationTarget::Remote(target)
                        && entry.remote.authority.is_none_or(|authority| {
                            authority.publication == publication
                                || self.is_held(target, authority.publication)
                        })
                })
        }

        fn register_remote_watcher_kind(
            &self,
            selected: ActorIncarnation,
            registration: RemoteWatcher,
            reciprocal: Option<&crate::envelope::LinkReqPayload>,
        ) -> RemoteWatcherSetup {
            let target_actor_id = selected.actor_id();
            let RemoteWatcher {
                destination: _,
                watcher,
                ref_id: monitor_id,
                is_link: _,
                publication,
                reciprocal_ref: _,
            } = registration;
            let shard_index = get_shard_index(target_actor_id);
            let refused =
                |caller: Option<&std::sync::MutexGuard<'_, HashMap<u64, ObservationEntry>>>| {
                    reciprocal.zip(caller).is_some_and(|(payload, entries)| {
                        !self.reciprocal_matches(
                            entries,
                            payload,
                            publication.expect("authenticated reciprocal publication"),
                        )
                    })
                };
            let register = |actor: &HewActor| {
                self.table[shard_index].access(|shard| {
                    let caller = reciprocal
                        .map(|_| crate::util::MutexExt::lock_or_recover(&*self.observations));
                    if refused(caller.as_ref()) {
                        return RemoteWatcherSetup::Refused;
                    }
                    let terminal = shard
                        .terminal_reasons
                        .get(&target_actor_id)
                        .copied()
                        .or_else(|| settled_end(actor));
                    if let Some(reason) = terminal {
                        return RemoteWatcherSetup::Terminal(RemoteTerminal {
                            reason,
                            close_fault: actor
                                .native_completion()
                                .and_then(|completion| completion.close_fault_payload()),
                        });
                    }
                    let target_serial = crate::pid::hew_pid_serial(target_actor_id);
                    let mut targets = self
                        .remote
                        .remote_targets
                        .lock()
                        .unwrap_or_else(PoisonError::into_inner);
                    let watchers = targets.entry(target_serial).or_default();
                    if !watchers.iter().any(|entry| {
                        entry.destination == registration.destination
                            && entry.watcher == watcher
                            && entry.ref_id == monitor_id
                            && entry.publication == publication
                    }) {
                        watchers.push(registration);
                        self.remote
                            .remote_watchers_registered_total
                            .fetch_add(1, Ordering::Relaxed);
                    }
                    RemoteWatcherSetup::Registered
                })
            };

            if let Some(result) =
                crate::lifetime::live_actors::with_live_incarnation(selected, |pin| {
                    register(pin.actor())
                })
            {
                return result;
            }
            self.retained_watcher_setup(selected, reciprocal.is_some(), refused)
        }

        /// A freed incarnation that handle values still name answers from the
        /// terminal result its identity retains, as a local `stopped` does.
        fn retained_watcher_setup(
            &self,
            selected: ActorIncarnation,
            reciprocal: bool,
            refused: impl Fn(Option<&std::sync::MutexGuard<'_, HashMap<u64, ObservationEntry>>>) -> bool,
        ) -> RemoteWatcherSetup {
            let Some(completion) = crate::lifetime::live_actors::retained_completion(selected)
            else {
                return RemoteWatcherSetup::TargetGone;
            };
            let target_actor_id = selected.actor_id();
            self.table[get_shard_index(target_actor_id)].access(|shard| {
                let caller =
                    reciprocal.then(|| crate::util::MutexExt::lock_or_recover(&*self.observations));
                if refused(caller.as_ref()) {
                    return RemoteWatcherSetup::Refused;
                }
                shard
                    .terminal_reasons
                    .get(&target_actor_id)
                    .copied()
                    .map_or(RemoteWatcherSetup::TargetGone, |reason| {
                        RemoteWatcherSetup::Terminal(RemoteTerminal {
                            reason,
                            close_fault: completion.close_fault_payload(),
                        })
                    })
            })
        }

        #[cfg(test)]
        pub(crate) fn register_remote_link_watcher_for_test(
            &self,
            target_serial: u64,
            watcher: Location,
            monitor_id: u64,
        ) {
            self.remote
                .remote_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .entry(target_serial)
                .or_default()
                .push(RemoteWatcher {
                    destination: Location::direct(
                        watcher.node(),
                        target_serial,
                        watcher.incarnation(),
                    )
                    .expect("test destination"),
                    publication: None,
                    reciprocal_ref: 0,
                    watcher,
                    ref_id: monitor_id,
                    is_link: true,
                });
        }

        pub(crate) fn remove_remote_watcher(
            &self,
            destination: Location,
            watcher: Location,
            monitor_id: u64,
        ) {
            let mut targets = crate::util::MutexExt::lock_or_recover(&self.remote.remote_targets);
            targets.retain(|_, watchers| {
                watchers.retain(|entry| {
                    !(entry.destination == destination
                        && entry.watcher == watcher
                        && entry.ref_id == monitor_id)
                });
                !watchers.is_empty()
            });
        }

        pub(crate) fn take_remote_watchers(&self, target_serial: u64) -> Vec<RemoteWatcherTarget> {
            self.remote
                .remote_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .remove(&target_serial)
                .map(|watchers| {
                    watchers
                        .into_iter()
                        .map(|entry| RemoteWatcherTarget {
                            destination: entry.destination,
                            publication: entry.publication,
                            watcher: entry.watcher,
                            ref_id: entry.ref_id,
                            is_link: entry.is_link,
                        })
                        .collect()
                })
                .unwrap_or_default()
        }

        pub(crate) fn prune_remote_watchers_for_owner(
            &self,
            dead_watcher: NodeId,
            session_incarnation: u32,
            publication: u64,
        ) -> usize {
            self.prune_remote_watchers_matching(|entry| {
                entry.watcher.node() == dead_watcher
                    && entry.watcher.incarnation() == session_incarnation
                    && entry.publication == Some(publication)
            })
        }

        fn prune_remote_watchers_matching(&self, matches: impl Fn(RemoteWatcher) -> bool) -> usize {
            let mut targets = self
                .remote
                .remote_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let mut pruned = 0;
            targets.retain(|_, watchers| {
                let before = watchers.len();
                watchers.retain(|entry| !matches(*entry));
                pruned += before - watchers.len();
                !watchers.is_empty()
            });
            pruned
        }

        pub(crate) fn remote_watchers_registered_total(&self) -> u64 {
            self.remote
                .remote_watchers_registered_total
                .load(Ordering::Relaxed)
        }

        pub(crate) fn remote_watcher_count(&self) -> usize {
            self.remote
                .remote_targets
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .values()
                .map(Vec::len)
                .sum()
        }

        pub(crate) fn pending_observation_count(&self) -> usize {
            self.observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .len()
        }

        #[expect(
            clippy::unused_self,
            reason = "mailbox delivery remains namespaced under the sole MonitorState authority"
        )]
        pub(crate) fn enqueue_down(
            &self,
            watcher_actor_id: u64,
            monitor_id: u64,
            target: Location,
            crash_kind: u32,
            end_reason: u8,
        ) {
            deliver_down_message(
                watcher_actor_id,
                HewDownMessage::remote(monitor_id, target, crash_kind, end_reason),
            );
        }

        #[expect(
            clippy::unused_self,
            reason = "mailbox delivery remains namespaced under the sole MonitorState authority"
        )]
        pub(crate) fn enqueue_lost(&self, down: MonitorDown) {
            if let Some(completion) = down.completion {
                completion.finish(crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
                return;
            }
            deliver_down_message(
                down.watcher_actor_id,
                HewDownMessage::remote_lost(down.monitor_id, down.target),
            );
        }

        #[expect(
            clippy::unused_self,
            reason = "mailbox delivery remains namespaced under the sole MonitorState authority"
        )]
        pub(crate) fn enqueue_shutdown(&self, down: MonitorDown) {
            if let Some(completion) = down.completion {
                completion.finish(crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
                return;
            }
            deliver_down_message(
                down.watcher_actor_id,
                HewDownMessage::remote_shutdown(down.monitor_id, down.target),
            );
        }
    }

    impl HewNotificationTarget {
        pub(crate) fn remote(target: Location) -> Self {
            Self {
                kind: match target.target() {
                    crate::node_identity::Target::Direct(_) => DOWN_TARGET_REMOTE,
                    crate::node_identity::Target::Role(_) => DOWN_TARGET_REMOTE_ROLE,
                },
                session_incarnation: target.incarnation(),
                node_hi: target.node().hi(),
                node_lo: target.node().lo(),
                slot: target.target().id(),
            }
        }

        pub(crate) fn remote_location(self) -> Option<Location> {
            let node = crate::node_identity::HewNodeId {
                hi: self.node_hi,
                lo: self.node_lo,
            }
            .into();
            match self.kind {
                DOWN_TARGET_REMOTE => {
                    Location::direct(node, self.slot, self.session_incarnation).ok()
                }
                DOWN_TARGET_REMOTE_ROLE => {
                    Location::role(node, self.slot, self.session_incarnation).ok()
                }
                _ => None,
            }
        }
    }

    impl HewDownMessage {
        pub(crate) fn remote(
            monitor_id: u64,
            target: Location,
            crash_kind: u32,
            end_reason: u8,
        ) -> Self {
            let reason = DownReason::try_from(end_reason).unwrap_or(DownReason::MonitorLost);
            Self {
                monitor_id,
                target: HewNotificationTarget::remote(target),
                reason_kind: reason as u32,
                crash_kind: if reason == DownReason::Crashed {
                    crash_kind
                } else {
                    0
                },
            }
        }

        pub(crate) fn remote_lost(monitor_id: u64, target: Location) -> Self {
            Self {
                monitor_id,
                target: HewNotificationTarget::remote(target),
                reason_kind: DOWN_REASON_MONITOR_LOST,
                crash_kind: 0,
            }
        }

        pub(crate) fn remote_shutdown(monitor_id: u64, target: Location) -> Self {
            Self {
                reason_kind: DOWN_REASON_LOCAL_SHUTDOWN,
                ..Self::remote_lost(monitor_id, target)
            }
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) use remote::{
    LinkDown, MonitorDown, ObservationAuthority, RemoteTerminal, RemoteWatcherSetup,
    RemoteWatcherTarget, ResumedObservation,
};

#[inline]
fn monitor_state() -> crate::platform::executor::RuntimeSubRef<MonitorState> {
    crate::platform::executor::current_monitors()
}

/// Resolve the per-runtime monitor state, tolerating a missing runtime.
///
/// The death and cleanup reads (`notify_monitors_on_death`,
/// `remove_all_monitors_for_actor`, `has_monitors_for_actor`) are reachable from
/// `hew_actor_trap` and the actor-free teardown, which run with OR without an
/// installed runtime — the supervisor-cascade unit tests trap a
/// manually-constructed actor that never installed a runtime guard. When the
/// monitor table lived in a process-global `LazyLock` these paths always found
/// an (empty) table and silently did nothing; moving it behind the fail-closed
/// [`monitor_state`] would instead abort "no runtime installed".
///
/// This resolver restores that tolerance: with no runtime there is no per-runtime
/// table, so there are no monitors to notify, remove, or count, and the caller
/// no-ops — exactly the old empty-global-table behaviour. The registration
/// surface (`hew_actor_monitor` / `hew_actor_demonitor`) keeps the fail-closed
/// [`monitor_state`], since recording a monitor requires its owning runtime
/// (mirroring the metrics register/mutate vs read split on
/// [`crate::runtime::rt_current_opt`]).
#[inline]
fn monitor_state_opt() -> Option<crate::platform::executor::RuntimeSubRef<MonitorState>> {
    crate::platform::executor::current_monitors_opt()
}

#[cfg(test)]
#[inline]
fn monitor_table_for_test(
) -> crate::platform::executor::RuntimeSubRef<[PoisonSafeRw<MonitorShard>; MONITOR_SHARDS]> {
    #[cfg(not(target_arch = "wasm32"))]
    {
        monitor_state().map(|s| &s.table)
    }
    #[cfg(target_arch = "wasm32")]
    {
        &monitor_state().table
    }
}

#[cfg(test)]
fn monitor_shard_for_runtime_test(
    rt: &crate::runtime::RuntimeInner,
    actor_id: u64,
) -> &PoisonSafeRw<MonitorShard> {
    &rt.monitors.table[get_shard_index(actor_id)]
}

fn get_shard_index(actor_id: u64) -> usize {
    #[expect(
        clippy::cast_possible_truncation,
        reason = "shard index is bounded by MONITOR_SHARDS (16)"
    )]
    {
        (actor_id as usize) % MONITOR_SHARDS
    }
}

fn terminal_monitor_reason(actor_state: i32) -> Option<i32> {
    if actor_state == HewActorState::Stopped as i32 || actor_state == HewActorState::Crashed as i32
    {
        Some(actor_state)
    } else {
        None
    }
}

pub const DOWN_TARGET_LOCAL: u32 = 0;
pub const DOWN_TARGET_REMOTE: u32 = 1;
pub const DOWN_TARGET_ROLE: u32 = 2;
pub const DOWN_TARGET_REMOTE_ROLE: u32 = 3;

/// Canonical monitor `DOWN` reason discriminants shared by local ends
/// ([`crate::internal::types::ActorEndReason`]) and remote wire `end_reason` bytes.
#[repr(u32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DownReason {
    Stopped = crate::internal::types::ActorEndReason::Stopped as u32,
    Terminated = crate::internal::types::ActorEndReason::Terminated as u32,
    Crashed = crate::internal::types::ActorEndReason::Crashed as u32,
    MonitorLost = 3,
    LocalShutdown = 4,
}

impl From<crate::internal::types::ActorEndReason> for DownReason {
    fn from(end: crate::internal::types::ActorEndReason) -> Self {
        match end {
            crate::internal::types::ActorEndReason::Stopped => Self::Stopped,
            crate::internal::types::ActorEndReason::Terminated => Self::Terminated,
            crate::internal::types::ActorEndReason::Crashed => Self::Crashed,
        }
    }
}

impl TryFrom<u8> for DownReason {
    type Error = u8;

    fn try_from(value: u8) -> Result<Self, Self::Error> {
        const STOPPED: u8 = DownReason::Stopped as u8;
        const TERMINATED: u8 = DownReason::Terminated as u8;
        const CRASHED: u8 = DownReason::Crashed as u8;
        const MONITOR_LOST: u8 = DownReason::MonitorLost as u8;
        const LOCAL_SHUTDOWN: u8 = DownReason::LocalShutdown as u8;
        match value {
            STOPPED => Ok(Self::Stopped),
            TERMINATED => Ok(Self::Terminated),
            CRASHED => Ok(Self::Crashed),
            MONITOR_LOST => Ok(Self::MonitorLost),
            LOCAL_SHUTDOWN => Ok(Self::LocalShutdown),
            other => Err(other),
        }
    }
}

impl TryFrom<u32> for DownReason {
    type Error = u32;

    fn try_from(value: u32) -> Result<Self, Self::Error> {
        const STOPPED: u32 = DownReason::Stopped as u32;
        const TERMINATED: u32 = DownReason::Terminated as u32;
        const CRASHED: u32 = DownReason::Crashed as u32;
        const MONITOR_LOST: u32 = DownReason::MonitorLost as u32;
        const LOCAL_SHUTDOWN: u32 = DownReason::LocalShutdown as u32;
        match value {
            STOPPED => Ok(Self::Stopped),
            TERMINATED => Ok(Self::Terminated),
            CRASHED => Ok(Self::Crashed),
            MONITOR_LOST => Ok(Self::MonitorLost),
            LOCAL_SHUTDOWN => Ok(Self::LocalShutdown),
            other => Err(other),
        }
    }
}

#[cfg(test)]
const DOWN_REASON_TERMINATED: u32 = DownReason::Terminated as u32;
#[cfg(test)]
const DOWN_REASON_CRASHED: u32 = DownReason::Crashed as u32;
#[cfg(not(target_arch = "wasm32"))]
const DOWN_REASON_MONITOR_LOST: u32 = DownReason::MonitorLost as u32;
#[cfg(not(target_arch = "wasm32"))]
const DOWN_REASON_LOCAL_SHUTDOWN: u32 = DownReason::LocalShutdown as u32;

const _: () = {
    use crate::internal::types::ActorEndReason;
    assert!(DownReason::Stopped as u32 == ActorEndReason::Stopped as u32);
    assert!(DownReason::Terminated as u32 == ActorEndReason::Terminated as u32);
    assert!(DownReason::Crashed as u32 == ActorEndReason::Crashed as u32);
    assert!(DownReason::MonitorLost as u32 == 3);
    assert!(DownReason::LocalShutdown as u32 == 4);
};

/// Shared physical target payload for monitor and link notifications.
#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HewNotificationTarget {
    pub kind: u32,
    pub session_incarnation: u32,
    pub node_hi: u64,
    pub node_lo: u64,
    pub slot: u64,
}

impl HewNotificationTarget {
    pub(crate) fn local(actor_id: u64) -> Self {
        Self {
            kind: DOWN_TARGET_LOCAL,
            session_incarnation: 0,
            node_hi: 0,
            node_lo: 0,
            slot: crate::pid::hew_pid_serial(actor_id),
        }
    }

    pub(crate) fn role(token: HewLocalPidId) -> Self {
        Self {
            kind: DOWN_TARGET_ROLE,
            session_incarnation: 0,
            node_hi: 0,
            node_lo: 0,
            // Stable local role tokens are semantic identities, not packed
            // actor PIDs. Keep the complete token in the shared slot word.
            slot: u64::try_from(token.as_usize()).expect("local role token fits notification slot"),
        }
    }
}

/// Fixed actor-mailbox DOWN payload.
#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HewDownMessage {
    pub monitor_id: u64,
    pub target: HewNotificationTarget,
    pub reason_kind: u32,
    pub crash_kind: u32,
}

impl HewDownMessage {
    fn new(monitor_id: u64, target: HewNotificationTarget, reason: TerminalMonitorReason) -> Self {
        let down_reason = DownReason::from(reason.end);
        Self {
            monitor_id,
            target,
            reason_kind: down_reason as u32,
            crash_kind: if down_reason == DownReason::Crashed {
                reason.crash_kind
            } else {
                0
            },
        }
    }

    fn local(monitor_id: u64, actor_id: u64, reason: TerminalMonitorReason) -> Self {
        Self::new(monitor_id, HewNotificationTarget::local(actor_id), reason)
    }

    /// A vacant role answers with how its last occupant ended.
    pub(crate) fn role(
        monitor_id: u64,
        token: HewLocalPidId,
        reason: TerminalMonitorReason,
    ) -> Self {
        Self::new(monitor_id, HewNotificationTarget::role(token), reason)
    }
}

const _: () = {
    assert!(std::mem::size_of::<HewNotificationTarget>() == 32);
    assert!(std::mem::size_of::<HewDownMessage>() == 48);
    assert!(std::mem::offset_of!(HewDownMessage, monitor_id) == 0);
    assert!(std::mem::offset_of!(HewDownMessage, target) == 8);
    assert!(std::mem::offset_of!(HewDownMessage, reason_kind) == 40);
    assert!(std::mem::offset_of!(HewDownMessage, crash_kind) == 44);
};

pub(crate) fn deliver_down_message(watcher_actor_id: u64, down_data: HewDownMessage) {
    let Some(monitoring_actor_pin) = pin_actor_by_id(watcher_actor_id) else {
        return;
    };
    let monitoring_actor = monitoring_actor_pin.as_ptr();
    let data_ptr = (&raw const down_data).cast::<c_void>();
    let data_size = std::mem::size_of::<HewDownMessage>();
    // SAFETY: ActorPin keeps the actor and mailbox live through enqueue,
    // terminal handoff, and the controlled-failure trap.
    let sent = unsafe {
        crate::actor::send_system_message(
            monitoring_actor,
            HewSysMsg::Down,
            data_ptr.cast_mut(),
            data_size,
        )
    };
    if sent {
        #[expect(
            clippy::cast_possible_wrap,
            reason = "HewDownMessage::reason_kind is a small enum discriminant (0..=4)"
        )]
        crate::tracing::record_retained_actor_event(
            monitoring_actor_pin.actor(),
            crate::tracing::SPAN_MONITOR_DOWN,
            down_data.reason_kind as i32,
        );
    }

    #[cfg(test)]
    run_notify_monitors_hook();

    if !sent {
        // Crucially this runs without LIVE_ACTORS held. Trap notification may
        // recurse through monitor/link lookup, while the ActorPin alone keeps
        // this allocation live.
        // SAFETY: ActorPin validates and retains `monitoring_actor`.
        unsafe {
            crate::actor::trap_live_actor(
                monitoring_actor,
                crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED,
            );
        }
    }
}

/// The one refusal `link` and `monitor` report: no current actor can receive
/// the exit or `DOWN`. Every other outcome is `Ok`; a dead, retired or
/// unreachable target answers with an immediate exit or `DOWN` instead.
pub const HEW_OBSERVATION_NO_CONTEXT: i32 = 1;

/// Abort when the 64-bit observation id space is spent: no id can name the
/// subscription, and reusing one would deliver to the wrong watcher.
pub(crate) fn observation_ids_exhausted() -> ! {
    crate::set_last_error("observation id space exhausted");
    eprintln!("hew: observation id space exhausted");
    std::process::abort()
}

/// Create a monitor: watcher monitors target.
///
/// Returns zero and writes a unique monitor id; a target that already exited
/// receives its `DOWN` at once. A null watcher is
/// [`HEW_OBSERVATION_NO_CONTEXT`]; a null target or out pointer breaks the
/// caller's contract and aborts.
///
/// # Safety
///
/// `target` and `out_monitor_id` must be valid pointers.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_monitor(
    watcher: *mut HewActor,
    target: *mut HewActor,
    out_monitor_id: *mut u64,
) -> i32 {
    if watcher.is_null() {
        return HEW_OBSERVATION_NO_CONTEXT;
    }
    if target.is_null() || out_monitor_id.is_null() {
        crate::set_last_error("hew_actor_monitor: null target or out pointer");
        std::process::abort();
    }

    // SAFETY: Caller guarantees both pointers are valid.
    let watcher_ref = unsafe { &*watcher };
    // SAFETY: Caller guarantees both pointers are valid.
    let target_ref = unsafe { &*target };

    // SAFETY: both borrowed actor allocations and the out pointer are valid.
    unsafe {
        register_local_monitor(
            watcher_ref.id,
            target_ref.id,
            Some(target_ref),
            out_monitor_id,
        )
    }
}

/// Register from the incarnation identity; a borrowed target is optional once
/// retirement has published terminal state and reclaimed its allocation.
unsafe fn register_local_monitor(
    watcher_id: u64,
    target_id: u64,
    target: Option<&HewActor>,
    out_monitor_id: *mut u64,
) -> i32 {
    if out_monitor_id.is_null() {
        return -1;
    }
    // Generate one shared local/remote observation ID.
    let state = monitor_state();
    let ref_id = state
        .next_observation_id()
        .unwrap_or_else(|| observation_ids_exhausted());

    let monitor_entry = MonitorEntry { ref_id };
    let observation = ObservationEntry {
        #[cfg(not(target_arch = "wasm32"))]
        remote: remote::ObservationRemote::EMPTY,
        target: ObservationTarget::Local(target_id),
        action: WatcherAction::Monitor {
            watcher_actor_id: watcher_id,
        },
    };

    let shard_index = get_shard_index(target_id);
    let terminal_reason = state.table[shard_index].access(|shard| {
        if let Some(&reason) = shard.terminal_reasons.get(&target_id) {
            Some(reason)
        } else if let Some(end) = target.and_then(settled_end) {
            Some(end)
        } else if target.is_none() {
            // A clean free can retire an incarnation without an earlier terminal
            // sweep. Its identity still produces an immediate normal exit.
            Some(TerminalMonitorReason::stopped())
        } else {
            shard
                .monitors
                .entry(target_id)
                .or_default()
                .push(monitor_entry.clone());

            shard.ref_to_monitor.insert(ref_id, target_id);
            state
                .observations
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .insert(ref_id, observation);
            None
        }
    });

    crate::tracing::record_substrate_event(target_id, crate::tracing::SPAN_MONITOR_CREATED, 0);

    if let Some(reason) = terminal_reason {
        let down = HewDownMessage::local(ref_id, target_id, reason);
        deliver_down_message(watcher_id, down);
    }

    // SAFETY: caller provided a writable out pointer; write only on success.
    unsafe { *out_monitor_id = ref_id };
    0
}

/// Monitor the current actor's local target, including a retired incarnation.
/// Status zero initializes the owned monitor ID; [`HEW_OBSERVATION_NO_CONTEXT`]
/// means no current actor.
/// Negative statuses are logical fault codes, never `LinkError` discriminants.
///
/// # Safety
/// `out_monitor_id` must be writable.
pub unsafe extern "C" fn hew_native_actor_monitor(
    target: HewLocalPidId,
    out_monitor_id: *mut u64,
) -> i32 {
    if out_monitor_id.is_null() {
        return -crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED;
    }
    let watcher = crate::actor::hew_actor_self();
    if watcher.is_null() {
        return HEW_OBSERVATION_NO_CONTEXT;
    }
    let Some(target) = crate::lifetime::local_handles::resolve_current_observed_target(target)
    else {
        return -crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED;
    };
    // SAFETY: the current activation retains this non-null watcher actor.
    let watcher_id = unsafe { (*watcher).id };
    match target {
        crate::lifetime::local_handles::ObservedActorTarget::Actor(observed) => {
            let target = pin_incarnation(observed);
            // SAFETY: the activation owns watcher; the optional pin protects
            // target; the caller provides a writable output slot.
            let status = unsafe {
                register_local_monitor(
                    watcher_id,
                    observed.actor_id(),
                    target
                        .as_ref()
                        .map(crate::lifetime::live_actors::ActorPin::actor),
                    out_monitor_id,
                )
            };
            if status == 0 {
                0
            } else {
                -crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
            }
        }
        crate::lifetime::local_handles::ObservedActorTarget::Role { token, .. } => {
            let (target, pin) = match crate::supervisor::pin_current_actor_role(token) {
                Ok(held) => held,
                Err(last) => {
                    let state = monitor_state();
                    let ref_id = state
                        .next_observation_id()
                        .unwrap_or_else(|| observation_ids_exhausted());
                    // This role has no current incarnation. Report the stable
                    // role identity once with how its last occupant ended; a
                    // later replacement is a separate observation.
                    deliver_down_message(watcher_id, HewDownMessage::role(ref_id, token, last));
                    // SAFETY: inherited from this function's writable output
                    // pointer contract.
                    unsafe { *out_monitor_id = ref_id };
                    return 0;
                }
            };
            // SAFETY: the activation owns watcher; `pin` retains the selected
            // target through registration.
            let status = unsafe {
                register_local_monitor(
                    watcher_id,
                    target.actor_id(),
                    Some(pin.actor()),
                    out_monitor_id,
                )
            };
            if status == 0 {
                0
            } else {
                -crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
            }
        }
    }
}

/// Create a monitor between two stable local actor identities.
///
/// Returns the same one-based monitor status vocabulary as
/// [`hew_actor_monitor`]. Missing, foreign-runtime, or retired handles report
/// `INVALID_TARGET` (`2`).
///
/// # Safety
/// `out_monitor_id` must be writable when non-null.
pub unsafe extern "C" fn hew_local_pid_monitor(
    watcher: HewLocalPidId,
    target: HewLocalPidId,
    out_monitor_id: *mut u64,
) -> i32 {
    const INVALID_TARGET: i32 = 2;

    let (Some(watcher), Some(target)) = (
        resolve_current_actor(watcher),
        resolve_current_actor(target),
    ) else {
        return INVALID_TARGET;
    };
    let Some(watcher_pin) = pin_incarnation(watcher) else {
        return INVALID_TARGET;
    };
    if watcher == target {
        #[cfg(test)]
        run_local_pid_monitor_registration_hook();
        // SAFETY: the one allocation is pinned and the out pointer follows
        // this function's contract.
        return unsafe {
            hew_actor_monitor(watcher_pin.as_ptr(), watcher_pin.as_ptr(), out_monitor_id)
        };
    }
    let Some(target_pin) = pin_incarnation(target) else {
        return INVALID_TARGET;
    };
    #[cfg(test)]
    run_local_pid_monitor_registration_hook();
    // SAFETY: both allocations stay pinned for the complete registration.
    unsafe { hew_actor_monitor(watcher_pin.as_ptr(), target_pin.as_ptr(), out_monitor_id) }
}

#[cfg(test)]
type LocalPidMonitorRegistrationHook = Option<(Arc<Barrier>, Arc<Barrier>)>;

#[cfg(test)]
static LOCAL_PID_MONITOR_REGISTRATION_HOOK: LazyLock<Mutex<LocalPidMonitorRegistrationHook>> =
    LazyLock::new(|| Mutex::new(None));

#[cfg(test)]
fn run_local_pid_monitor_registration_hook() {
    let hook = LOCAL_PID_MONITOR_REGISTRATION_HOOK
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .clone();
    if let Some((entered, release)) = hook {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
struct LocalPidMonitorRegistrationHookGuard;

#[cfg(test)]
impl LocalPidMonitorRegistrationHookGuard {
    fn install(entered: Arc<Barrier>, release: Arc<Barrier>) -> Self {
        *LOCAL_PID_MONITOR_REGISTRATION_HOOK
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some((entered, release));
        Self
    }
}

#[cfg(test)]
impl Drop for LocalPidMonitorRegistrationHookGuard {
    fn drop(&mut self) {
        *LOCAL_PID_MONITOR_REGISTRATION_HOOK
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = None;
    }
}

/// Rust convenience wrapper around the explicit status/out-id monitor ABI.
///
/// # Safety
///
/// `watcher` and `target` must satisfy [`hew_actor_monitor`]'s pointer contract.
///
/// # Errors
///
/// Returns the non-zero monitor setup status when registration fails.
pub unsafe fn register_actor_monitor(
    watcher: *mut HewActor,
    target: *mut HewActor,
) -> Result<u64, i32> {
    let mut monitor_id = 0;
    // SAFETY: inherited from the caller; the local out pointer is writable.
    let status = unsafe { hew_actor_monitor(watcher, target, &raw mut monitor_id) };
    if status == 0 {
        Ok(monitor_id)
    } else {
        Err(status)
    }
}

/// Remove a monitor by its reference ID.
///
/// **Silent-Ok contract** — this function is idempotent and never panics:
///
/// - `ref_id == 0`: early-returns immediately (no-op).
/// - Unknown `ref_id` (already removed, or never registered): scans all shards,
///   finds nothing, and returns silently.
/// - Valid live `ref_id`: removes the entry from both `ref_to_monitor` and the
///   target's `monitors` list, then returns.
///
/// Repeated removal of the same registration is safe: the second call
/// finds no entry and returns silently.
///
/// When a target actor is freed, `remove_all_monitors_for_actor` sweeps its
/// `ref_to_monitor` entries first. A subsequent `hew_actor_demonitor` call for
/// any of those stale `ref_id` values falls through the unknown-id path above
/// and returns silently.
#[no_mangle]
pub extern "C" fn hew_actor_demonitor(ref_id: u64) {
    if ref_id == 0 {
        return;
    }

    let Some(state) = monitor_state_opt() else {
        return;
    };
    let entry = state
        .observations
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .remove(&ref_id);
    let Some(entry) = entry else {
        return;
    };
    match entry.target {
        ObservationTarget::Local(target_id) => {
            let shard_index = get_shard_index(target_id);
            state.table[shard_index].access(|shard| {
                shard.ref_to_monitor.remove(&ref_id);
                if let Some(monitor_list) = shard.monitors.get_mut(&target_id) {
                    monitor_list.retain(|entry| entry.ref_id != ref_id);
                    if monitor_list.is_empty() {
                        shard.monitors.remove(&target_id);
                    }
                }
            });
        }
        #[cfg(not(target_arch = "wasm32"))]
        ObservationTarget::Remote(target) => {
            remote::demonitor_observation(&entry, ref_id, target);
            if let Some(grant) = entry.remote.grant {
                grant.release();
            }
        }
    }
}

/// Send DOWN notifications to all actors monitoring the dead actor.
///
/// This function is called from `hew_actor_trap` after the actor has
/// transitioned to a terminal state. It removes all monitors for the
/// dead actor and sends DOWN messages to all monitoring actors.
pub(crate) fn notify_monitors_on_end(
    target: ActorIncarnation,
    reason: TerminalMonitorReason,
    close_fault: Option<&(i32, String)>,
) {
    let actor_id = target.actor_id();
    let shard_index = get_shard_index(actor_id);
    // No runtime → no per-runtime monitor table → no monitors to notify. This
    // path is reachable from `hew_actor_trap` without an installed runtime
    // (supervisor-cascade unit tests), and the old process-global table simply
    // had no entries to sweep there. Tolerate it as before.
    let Some(state) = monitor_state_opt() else {
        return;
    };

    // Take all monitors for this actor ID.
    let (monitors, remote_watchers) = state.table[shard_index].access(|shard| {
        let monitors = shard.monitors.remove(&actor_id).unwrap_or_default();
        if crate::lifetime::live_actors::has_identity(target) {
            shard.terminal_reasons.insert(actor_id, reason);
        }

        // Also remove from ref_to_monitor mapping
        for monitor in &monitors {
            shard.ref_to_monitor.remove(&monitor.ref_id);
        }

        let remote_watchers =
            crate::platform::host_io::take_remote_watchers_for_actor(&state, actor_id);
        (monitors, remote_watchers)
    });

    #[cfg(not(target_arch = "wasm32"))]
    state.remember_link_ends(actor_id, reason);

    let claimed: Vec<_> = {
        let mut observations = state
            .observations
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        monitors
            .into_iter()
            .filter_map(|monitor| {
                let entry = observations.remove(&monitor.ref_id)?;
                match (entry.target, entry.action) {
                    (
                        ObservationTarget::Local(target),
                        WatcherAction::Monitor { watcher_actor_id },
                    ) if target == actor_id => Some((monitor.ref_id, watcher_actor_id)),
                    _ => None,
                }
            })
            .collect()
    };

    for (monitor_id, watcher_actor_id) in claimed {
        deliver_down_message(
            watcher_actor_id,
            HewDownMessage::local(monitor_id, actor_id, reason),
        );
    }

    // Cross-node terminal sweep: if any REMOTE node monitors this
    // locally-dying actor, fan out a CTRL_MONITOR_DOWN carrying the same
    // terminal reason. The distributed table keys on the actor's serial; the
    // fan-out is fail-closed and no-ops when no remote watcher exists or no
    // node/conn-mgr is installed, so the local sweep above is unaffected.
    crate::platform::host_io::fan_out_remote_monitor_down(remote_watchers, reason, close_fault);
}

#[cfg(test)]
pub(crate) fn notify_monitors_on_death(actor_id: u64, state: i32, code: i32) {
    let target =
        crate::lifetime::live_actors::identity_of_serial(crate::pid::hew_pid_serial(actor_id))
            .unwrap_or_else(|| ActorIncarnation::from_parts(actor_id, HewLocalPidId::INVALID));
    notify_monitors_on_end(
        target,
        TerminalMonitorReason::new(
            crate::internal::types::ActorEndReason::from_terminal(state, false),
            code,
        ),
        None,
    );
}

#[cfg(test)]
type NotifyMonitorsHook = Option<(Arc<Barrier>, Arc<Barrier>)>;

#[cfg(test)]
static NOTIFY_MONITORS_HOOK: LazyLock<Mutex<NotifyMonitorsHook>> =
    LazyLock::new(|| Mutex::new(None));

#[cfg(test)]
fn run_notify_monitors_hook() {
    let hook = {
        let guard = NOTIFY_MONITORS_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        guard.clone()
    };

    if let Some((entered, release)) = hook {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
struct NotifyMonitorsHookGuard;

#[cfg(test)]
impl NotifyMonitorsHookGuard {
    fn install(entered: Arc<Barrier>, release: Arc<Barrier>) -> Self {
        let mut guard = NOTIFY_MONITORS_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *guard = Some((entered, release));
        Self
    }
}

#[cfg(test)]
impl Drop for NotifyMonitorsHookGuard {
    fn drop(&mut self) {
        let mut guard = NOTIFY_MONITORS_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *guard = None;
    }
}

/// Remove all monitor entries for a dying actor — both as a monitored target
/// and as a monitoring watcher — from all shards.
///
/// Called from `hew_actor_free` before deallocation to prevent
/// `notify_monitors_on_death` from dereferencing freed memory.
pub(crate) fn remove_all_monitors_for_actor(actor_id: u64, _actor_addr: *mut HewActor) {
    // Like `notify_monitors_on_death`, this teardown read runs from the actor
    // free path with OR without an installed runtime. No runtime → no table →
    // no entries to scrub, matching the old empty-global-table no-op.
    let Some(state) = monitor_state_opt() else {
        return;
    };

    // Remove any monitors-on-this-actor entry from its shard.
    let own_shard = get_shard_index(actor_id);
    let target_refs = state.table[own_shard].access(|shard| {
        // Retained actor values keep the terminal cause independently of live
        // registrations, until the final identity value is released.
        let monitors = shard.monitors.remove(&actor_id).unwrap_or_default();
        for m in &monitors {
            shard.ref_to_monitor.remove(&m.ref_id);
        }
        monitors
            .into_iter()
            .map(|monitor| monitor.ref_id)
            .collect::<Vec<_>>()
    });
    let watcher_local_refs: Vec<(u64, u64)> = {
        let mut observations = state
            .observations
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        for ref_id in target_refs {
            observations.remove(&ref_id);
        }
        let refs: Vec<_> = observations
            .iter()
            .filter_map(|(&ref_id, entry)| {
                let owns = entry.action.belongs_to(actor_id);
                if !owns {
                    return None;
                }
                match entry.target {
                    ObservationTarget::Local(target) => Some((ref_id, target)),
                    #[cfg(not(target_arch = "wasm32"))]
                    ObservationTarget::Remote(_) => Some((ref_id, 0)),
                }
            })
            .collect();
        for (ref_id, _) in &refs {
            observations.remove(ref_id);
        }
        refs
    };

    for (ref_id, target_id) in watcher_local_refs {
        if target_id != 0 {
            state.table[get_shard_index(target_id)].access(|shard| {
                shard.ref_to_monitor.remove(&ref_id);
                if let Some(monitors) = shard.monitors.get_mut(&target_id) {
                    monitors.retain(|monitor| monitor.ref_id != ref_id);
                    if monitors.is_empty() {
                        shard.monitors.remove(&target_id);
                    }
                }
            });
        }
    }
}

/// Returns true if any monitor entries reference the given actor (as monitored
/// target by ID or as watcher by address).
#[cfg(test)]
pub(crate) fn has_monitors_for_actor(actor_id: u64, _actor_addr: *mut HewActor) -> bool {
    let state = monitor_state();
    let observations = state
        .observations
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    observations.values().any(|entry| {
        matches!(entry.target, ObservationTarget::Local(target) if target == actor_id)
            || entry.action.belongs_to(actor_id)
    })
}

/// Returns true if any monitor index still contains `ref_id`.
#[cfg(test)]
fn has_monitor_ref_in_any_index(ref_id: u64) -> bool {
    let state = monitor_state();
    if state
        .observations
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .contains_key(&ref_id)
    {
        return true;
    }
    state.table.iter().any(|shard| {
        shard.read_access(|shard| {
            shard.ref_to_monitor.contains_key(&ref_id)
                || shard
                    .monitors
                    .values()
                    .any(|entries| entries.iter().any(|entry| entry.ref_id == ref_id))
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicI32, AtomicPtr};

    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    unsafe fn monitor_for_test(watcher: *mut HewActor, target: *mut HewActor) -> u64 {
        let mut monitor_id = 0;
        // SAFETY: caller supplies the actor pointers; the out pointer is writable.
        let status = unsafe { hew_actor_monitor(watcher, target, &raw mut monitor_id) };
        assert_eq!(status, 0);
        monitor_id
    }

    #[test]
    fn local_pid_monitor_resolves_both_actor_identities_and_rejects_stale_target() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: empty state and no-op dispatch form valid actor spawns.
        let watcher =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: same contract as watcher.
        let target =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        assert!(!watcher.is_null() && !target.is_null());
        // SAFETY: both actors remain live through monitor registration.
        let (watcher_id, watcher_token, target_id, target_token) = unsafe {
            (
                (*watcher).id,
                (*watcher).local_pid_id,
                (*target).id,
                (*target).local_pid_id,
            )
        };

        let mut monitor_id = 0;
        assert_eq!(
            unsafe {
                // SAFETY: out pointer is writable and both tokens resolve live actors.
                hew_local_pid_monitor(watcher_token, target_token, &raw mut monitor_id)
            },
            0
        );
        assert_ne!(monitor_id, 0);
        assert!(has_monitors_for_actor(watcher_id, watcher));
        assert!(has_monitors_for_actor(target_id, target));
        hew_actor_demonitor(monitor_id);
        assert!(!has_monitors_for_actor(watcher_id, watcher));
        assert!(!has_monitors_for_actor(target_id, target));

        let mut self_monitor_id = 0;
        assert_eq!(
            unsafe {
                // SAFETY: out pointer is writable; one live token supplies both roles.
                hew_local_pid_monitor(watcher_token, watcher_token, &raw mut self_monitor_id)
            },
            0
        );
        hew_actor_demonitor(self_monitor_id);
        assert!(!has_monitors_for_actor(watcher_id, watcher));

        // SAFETY: target is idle and no monitor remains.
        assert_eq!(unsafe { crate::actor::hew_actor_free(target) }, 0);
        let mut unchanged = u64::MAX;
        assert_eq!(
            unsafe {
                // SAFETY: out pointer is writable; stale target fails before write.
                hew_local_pid_monitor(watcher_token, target_token, &raw mut unchanged)
            },
            2
        );
        assert_eq!(unchanged, u64::MAX);

        // SAFETY: watcher remains idle and owned by this test.
        assert_eq!(unsafe { crate::actor::hew_actor_free(watcher) }, 0);
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn native_monitor_reclaimed_target_preserves_terminal_cause_and_context() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: empty actors are test-owned; no scheduler workers execute them.
        unsafe {
            let watcher =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            let target =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            assert!(!watcher.is_null() && !target.is_null());
            let target_id = (*target).id;
            let token = (*target).local_pid_id;
            crate::lifetime::local_handles::hew_actor_handle_retain(token);
            let mut id = u64::MAX;
            let previous = crate::execution_context::set_current_context(std::ptr::null_mut());
            assert_eq!(
                hew_native_actor_monitor(token, &raw mut id),
                HEW_OBSERVATION_NO_CONTEXT
            );
            assert_eq!(id, u64::MAX, "NoContext must not initialize an owner");
            assert_eq!(
                crate::link::hew_native_actor_link(token),
                HEW_OBSERVATION_NO_CONTEXT
            );

            let mut context = crate::execution_context::HewExecutionContext {
                actor: watcher,
                actor_id: (*watcher).id,
                ..Default::default()
            };
            let _ = crate::execution_context::set_current_context(&raw mut context);
            assert_eq!(hew_native_actor_monitor(token, &raw mut id), 0);
            assert!(has_monitor_ref_in_any_index(id));
            hew_actor_demonitor(id);
            hew_actor_demonitor(id);
            assert!(!has_monitor_ref_in_any_index(id));
            let (_, wake) = crate::wake::blocking::Readiness::new();
            let observation =
                crate::actor_observe::hew_native_actor_observe_new(token, 1, wake.descriptor());
            assert_eq!(
                crate::actor_observe::hew_native_actor_observe_poll(observation),
                0
            );
            assert!(crate::link::has_links_for_actor((*watcher).id, watcher));
            crate::actor_observe::hew_native_actor_observe_free(observation);
            assert!(!crate::link::has_links_for_actor((*watcher).id, watcher));
            assert_eq!(crate::link::hew_native_actor_link(token), 0);
            let duplicate =
                crate::actor_observe::hew_native_actor_observe_new(token, 1, wake.descriptor());
            crate::actor_observe::hew_native_actor_observe_free(duplicate);
            assert!(
                crate::link::has_links_for_actor((*watcher).id, watcher),
                "cancelling a duplicate setup removed an existing link"
            );
            crate::link::hew_native_actor_unlink(token);

            let crash = crate::internal::types::HEW_TRAP_DIVIDE_BY_ZERO;
            let crash_kind = crate::internal::types::CrashKind::tag_from_error_code(crash);
            (*target)
                .actor_state
                .store(HewActorState::Crashed as i32, Ordering::Release);
            (*target).error_code.store(crash, Ordering::Release);
            notify_monitors_on_death(target_id, HewActorState::Crashed as i32, crash);
            assert_eq!(crate::actor::hew_actor_free(target), 0);
            assert!(pin_actor_by_id(target_id).is_none());
            (*watcher)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            // Linking a retired incarnation succeeds and delivers its exit.
            assert_eq!(crate::link::hew_native_actor_link(token), 0);
            let mailbox = (*watcher).mailbox.cast::<mailbox::HewMailbox>();
            let exit = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!exit.is_null(), "retired link target must deliver a crash");
            assert_eq!((*exit).msg_type, HewSysMsg::Exit.as_i32());
            let payload = *((*exit).data.cast::<crate::link::ExitMessage>());
            assert_eq!(payload.reason, crash);
            assert_eq!(payload.crash_kind, crash_kind);
            mailbox::hew_msg_node_free(exit);
            for _ in 0..2 {
                let previous_id = id;
                assert_eq!(hew_native_actor_monitor(token, &raw mut id), 0);
                assert_ne!(id, previous_id);
                let node = mailbox::hew_mailbox_try_recv_sys(mailbox);
                assert!(
                    !node.is_null(),
                    "retired monitor must immediately deliver DOWN"
                );
                let down = &*((*node).data.cast::<HewDownMessage>());
                assert_eq!((*node).msg_type, HewSysMsg::Down.as_i32());
                assert_eq!(down.monitor_id, id);
                assert_eq!(down.target.kind, DOWN_TARGET_LOCAL);
                assert_eq!(down.target.slot, crate::pid::hew_pid_serial(target_id));
                assert_eq!(down.reason_kind, DOWN_REASON_CRASHED);
                assert_eq!(down.crash_kind, crash_kind.cast_unsigned());
                mailbox::hew_msg_node_free(node);
                hew_actor_demonitor(id);
                assert!(!has_monitor_ref_in_any_index(id));
            }
            assert!(mailbox::hew_mailbox_try_recv_sys(mailbox).is_null());
            crate::lifetime::local_handles::hew_actor_handle_release(token);
            let _ = crate::execution_context::set_current_context(previous);
            (*watcher)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        }
    }

    fn local_pid_monitor_registration_race(free_watcher: bool) {
        let _guard = crate::runtime_test_guard();
        // SAFETY: empty state and no-op dispatch form valid actor spawns.
        let watcher =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: same contract as watcher.
        let target =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        assert!(!watcher.is_null() && !target.is_null());
        // SAFETY: both fresh actors are live.
        let (watcher_id, watcher_token, target_id, target_token) = unsafe {
            (
                (*watcher).id,
                (*watcher).local_pid_id,
                (*target).id,
                (*target).local_pid_id,
            )
        };

        let registration_entered = Arc::new(Barrier::new(2));
        let registration_release = Arc::new(Barrier::new(2));
        let _registration_hook = LocalPidMonitorRegistrationHookGuard::install(
            registration_entered.clone(),
            registration_release.clone(),
        );
        let free_entered = Arc::new(Barrier::new(2));
        let free_release = Arc::new(Barrier::new(2));
        let _free_hook = if free_watcher {
            crate::actor::install_free_post_retire_registration_hook_for_test(
                watcher_id,
                free_entered.clone(),
                free_release.clone(),
            )
        } else {
            crate::actor::install_free_pre_latch_registration_hook_for_test(
                target_id,
                free_entered.clone(),
                free_release.clone(),
            )
        };
        let registration = std::thread::spawn(move || {
            let mut monitor_id = 0;
            // SAFETY: the out pointer is thread-local and writable.
            let status =
                unsafe { hew_local_pid_monitor(watcher_token, target_token, &raw mut monitor_id) };
            (status, monitor_id)
        });
        registration_entered.wait();

        let retired_ptr = if free_watcher { watcher } else { target };
        let retired_id = if free_watcher { watcher_id } else { target_id };
        let retired_addr = retired_ptr as usize;
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let free = std::thread::spawn(move || {
            // SAFETY: the spawned actor remains allocated until its pins drain.
            let rc = unsafe { crate::actor::hew_actor_free(retired_addr as *mut HewActor) };
            done_tx.send(rc).expect("free completion receiver");
        });
        free_entered.wait();
        assert_eq!(
            crate::lifetime::live_actors::is_actor_live_with_id(retired_id, retired_ptr),
            !free_watcher,
            "watcher test pauses after retirement; target test pauses before latch"
        );
        assert!(
            matches!(
                done_rx.try_recv(),
                Err(std::sync::mpsc::TryRecvError::Empty)
            ),
            "free must await the pinned registration before its final scrub"
        );

        registration_release.wait();
        let (status, monitor_id) = registration.join().expect("monitor registration thread");
        assert_eq!(status, 0);
        assert_ne!(monitor_id, 0);
        assert!(has_monitor_ref_in_any_index(monitor_id));
        assert!(has_monitors_for_actor(watcher_id, watcher));
        assert!(has_monitors_for_actor(target_id, target));

        free_release.wait();
        free.join().expect("free thread");
        assert_eq!(done_rx.recv().expect("free result"), 0);

        assert!(!has_monitors_for_actor(watcher_id, std::ptr::null_mut()));
        assert!(!has_monitors_for_actor(target_id, std::ptr::null_mut()));
        assert!(!has_monitor_ref_in_any_index(monitor_id));
        hew_actor_demonitor(monitor_id);

        let survivor = if free_watcher { target } else { watcher };
        // SAFETY: survivor is still allocated, live, and quiescent/terminal.
        assert_eq!(unsafe { crate::actor::hew_actor_free(survivor) }, 0);
    }

    #[test]
    fn target_free_waits_for_pinned_local_monitor_then_scrubs_registry() {
        local_pid_monitor_registration_race(false);
    }

    #[test]
    fn watcher_free_waits_for_pinned_local_monitor_then_scrubs_registry() {
        local_pid_monitor_registration_race(true);
    }

    fn create_test_actor(id: u64) -> HewActor {
        HewActor {
            sched_link_next: AtomicPtr::new(std::ptr::null_mut()),
            id,
            state: std::ptr::null_mut(),
            state_size: 0,
            dispatch: None,
            mailbox: std::ptr::null_mut(),
            actor_state: AtomicI32::new(HewActorState::Idle as i32),
            budget: AtomicI32::new(0),
            init_state: std::ptr::null_mut(),
            init_state_size: 0,
            coalesce_match_fn: None,
            terminate_fn: None,
            state_drop_fn: None,
            state_clone_fn: None,
            terminate_called: AtomicBool::new(false),
            terminate_finished: AtomicBool::new(false),
            dispatch_active: AtomicBool::new(false),
            error_code: AtomicI32::new(0),
            supervisor: std::ptr::null_mut(),
            supervisor_child_index: 0,
            priority: AtomicI32::new(1),
            idle_count: AtomicI32::new(0),
            hibernation_threshold: AtomicI32::new(0),
            hibernating: AtomicI32::new(0),
            prof_messages_processed: AtomicU64::new(0),
            prof_processing_time_ns: AtomicU64::new(0),
            suspended_cont: AtomicPtr::new(std::ptr::null_mut()),
            cont_tag: AtomicI32::new(crate::internal::types::ContTag::Empty as i32),
            pending_wake: AtomicBool::new(false),
            suspended_reply_channel: AtomicPtr::new(std::ptr::null_mut()),
            suspended_cancel_token: AtomicPtr::new(std::ptr::null_mut()),
            runtime_id: crate::runtime_id::RuntimeId::DEFAULT,
            runtime: crate::platform::executor::RuntimeHandle::null(),
            send_pin_count: std::sync::atomic::AtomicU32::new(0),
            local_pid_id: crate::lifetime::local_handles::HewLocalPidId::INVALID,
            sys_dispatch: None,
            state_drop_consumed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            external_trap: crate::actor::ExternalTrap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        }
    }

    /// Tiny Rust-side model of the Hew `MonitorRef` wrapper.
    ///
    /// `close(self)` performs an explicit demonitor, then `Drop` runs on the
    /// consumed value at scope-exit from `close()`, producing the second call
    /// that the Hew lowering relies on being idempotent.
    struct TestMonitorRef {
        ref_id: u64,
    }

    impl TestMonitorRef {
        fn new(ref_id: u64) -> Self {
            Self { ref_id }
        }

        fn close(self) {
            hew_actor_demonitor(self.ref_id);
        }
    }

    impl Drop for TestMonitorRef {
        fn drop(&mut self) {
            hew_actor_demonitor(self.ref_id);
        }
    }

    struct MonitorTestGuard {
        _enter: crate::runtime::EnterGuard,
        _rt: Box<crate::runtime::RuntimeInner>,
    }

    fn guard() -> MonitorTestGuard {
        let rt = Box::new(crate::runtime::RuntimeInner::new(
            crate::scheduler::worker_less_scheduler(),
        ));
        // SAFETY: the guard owns `rt` and drops `_enter` before it, so the
        // entered runtime outlives the thread-local selection that names it.
        let enter = unsafe { crate::runtime::enter(&rt) };
        MonitorTestGuard {
            _enter: enter,
            _rt: rt,
        }
    }

    #[test]
    fn test_monitor_creation_and_demonitor() {
        let _g = guard();
        // Use unique IDs to avoid collisions with parallel tests.
        let watcher_id = 10_100;
        let target_id = 10_200;
        let mut watcher = create_test_actor(watcher_id);
        let mut target = create_test_actor(target_id);

        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Both pointers are valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };

        assert_ne!(ref_id, 0);

        let shard_index = get_shard_index(target_id);
        monitor_table_for_test()[shard_index].read_access(|shard| {
            let monitors = shard
                .monitors
                .get(&target_id)
                .expect("monitor should exist");
            // Find our specific monitor entry.
            let our_monitor = monitors.iter().find(|m| m.ref_id == ref_id);
            assert!(our_monitor.is_some(), "our monitor entry should exist");
            assert!(shard.ref_to_monitor.contains_key(&ref_id));
        });
        let observation = monitor_state()
            .observations
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(&ref_id)
            .cloned();
        assert!(matches!(observation, Some(ObservationEntry {
            target: ObservationTarget::Local(target),
            action: WatcherAction::Monitor { watcher_actor_id }, ..
        }) if target == target_id && watcher_actor_id == watcher_id));

        // Remove monitor
        hew_actor_demonitor(ref_id);

        monitor_table_for_test()[shard_index].read_access(|shard| {
            assert!(
                !shard.monitors.contains_key(&target_id)
                    || shard
                        .monitors
                        .get(&target_id)
                        .is_none_or(std::vec::Vec::is_empty)
            );
            assert!(!shard.ref_to_monitor.contains_key(&ref_id));
        });
    }

    #[test]
    fn test_multiple_monitors_same_target() {
        let _g = guard();
        // Use unique IDs to avoid collisions with parallel tests.
        let mut watcher1 = create_test_actor(20_100);
        let mut watcher2 = create_test_actor(20_110);
        let mut target = create_test_actor(20_200);

        let watcher1_ptr = &raw mut watcher1;
        let watcher2_ptr = &raw mut watcher2;
        let target_ptr = &raw mut target;

        // SAFETY: Both pointers are valid stack-allocated test actors.
        let ref_id1 = unsafe { monitor_for_test(watcher1_ptr, target_ptr) };
        // SAFETY: Both pointers are valid stack-allocated test actors.
        let ref_id2 = unsafe { monitor_for_test(watcher2_ptr, target_ptr) };

        assert_ne!(ref_id1, ref_id2);

        let shard_index = get_shard_index(20_200);
        monitor_table_for_test()[shard_index].read_access(|shard| {
            let monitors = shard.monitors.get(&20_200).expect("monitors should exist");
            assert_eq!(monitors.len(), 2);
        });

        // Remove first monitor
        hew_actor_demonitor(ref_id1);

        monitor_table_for_test()[shard_index].read_access(|shard| {
            let monitors = shard
                .monitors
                .get(&20_200)
                .expect("one monitor should remain");
            assert_eq!(monitors.len(), 1);
            assert_eq!(monitors[0].ref_id, ref_id2);
        });

        // Remove second monitor
        hew_actor_demonitor(ref_id2);

        monitor_table_for_test()[shard_index].read_access(|shard| {
            assert!(
                !shard.monitors.contains_key(&20_200)
                    || shard
                        .monitors
                        .get(&20_200)
                        .is_none_or(std::vec::Vec::is_empty)
            );
        });
    }

    #[test]
    fn test_null_actor_handling() {
        let _g = guard();
        let mut actor = create_test_actor(300);
        let actor_ptr = &raw mut actor;

        // No current actor is the one refusal; it must not write the out id.
        // SAFETY: a null watcher is checked before any other pointer is read.
        unsafe {
            let mut monitor_id = 99;
            assert_eq!(
                hew_actor_monitor(std::ptr::null_mut(), actor_ptr, &raw mut monitor_id),
                HEW_OBSERVATION_NO_CONTEXT
            );
            assert_eq!(monitor_id, 99, "failure must not write the out id");
        }

        // Demonitor with invalid ref_id should not panic
        hew_actor_demonitor(0);
        hew_actor_demonitor(99999);
    }

    #[test]
    fn remove_all_monitors_clears_target_and_watcher_entries() {
        let _g = guard();
        // Use unique IDs (40xxx) to avoid collisions.
        let mut watcher = create_test_actor(40_100);
        let mut target = create_test_actor(40_200);
        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };
        assert_ne!(ref_id, 0);

        // Precondition: target has monitors, watcher appears as a watcher.
        assert!(has_monitors_for_actor(40_200, target_ptr));

        // Act: remove all monitor entries for the target.
        remove_all_monitors_for_actor(40_200, target_ptr);

        // Target's own monitored-entry should be gone.
        assert!(
            !has_monitors_for_actor(40_200, target_ptr),
            "target should have no monitor entries after cleanup"
        );
    }

    #[test]
    fn remove_all_monitors_as_watcher_clears_watcher_entries() {
        let _g = guard();
        // Unique IDs (41xxx).
        let mut watcher = create_test_actor(41_100);
        let mut target = create_test_actor(41_200);
        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };
        assert_ne!(ref_id, 0);

        // Act: remove all entries where watcher appears (as if freeing watcher).
        remove_all_monitors_for_actor(41_100, watcher_ptr);

        // Watcher's address should be purged from target's monitor list.
        let shard = get_shard_index(41_200);
        monitor_table_for_test()[shard].read_access(|table| {
            let remaining = table.monitors.get(&41_200);
            assert!(
                remaining.is_none() || remaining.unwrap().is_empty(),
                "target's monitor list should no longer contain the freed watcher"
            );
        });
    }

    #[test]
    fn remove_all_monitors_no_monitors_does_not_panic() {
        let _g = guard();
        let actor = create_test_actor(40_300);
        let ptr = (&raw const actor).cast_mut();
        remove_all_monitors_for_actor(40_300, ptr);
        assert!(!has_monitors_for_actor(40_300, ptr));
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn notify_monitors_keeps_actor_live_through_sys_send() {
        let _guard = crate::runtime_test_guard();
        let entered = Arc::new(Barrier::new(2));
        let release = Arc::new(Barrier::new(2));
        let _hook = NotifyMonitorsHookGuard::install(Arc::clone(&entered), Arc::clone(&release));

        // SAFETY: spawned actors are owned by this test and freed before return.
        unsafe {
            let watcher =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            let target =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            assert!(!watcher.is_null());
            assert!(!target.is_null());

            (*watcher).actor_state.store(
                HewActorState::Runnable as i32,
                std::sync::atomic::Ordering::Release,
            );

            let ref_id = monitor_for_test(watcher, target);
            assert_ne!(ref_id, 0);

            let target_id = (*target).id;
            let notify = std::thread::spawn(move || {
                notify_monitors_on_death(target_id, HewActorState::Crashed as i32, 0);
            });
            entered.wait();

            // The DOWN message has now been delivered: `notify` is parked in
            // the hook still holding the LIVE_ACTORS lock. Verify delivery
            // from the main thread *before* spawning the free thread, so the
            // thread-spawn happens-before edge orders this read + node free
            // ahead of the free thread's mailbox teardown (rather than racing
            // its drain through the TSan-invisible std `Barrier`).
            let mailbox = (*watcher).mailbox.cast::<mailbox::HewMailbox>();
            let node = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, HewSysMsg::Down.as_i32());
            let payload = &*((*node).data.cast::<HewDownMessage>());
            assert_eq!(payload.monitor_id, ref_id);
            assert_eq!(payload.target.kind, DOWN_TARGET_LOCAL);
            assert_eq!(payload.target.slot, crate::pid::hew_pid_serial(target_id));
            assert_eq!(payload.reason_kind, DOWN_REASON_CRASHED);
            mailbox::hew_msg_node_free(node);

            (*watcher).actor_state.store(
                HewActorState::Idle as i32,
                std::sync::atomic::Ordering::Release,
            );

            let free_started = Arc::new(std::sync::atomic::AtomicBool::new(false));
            let free_done = Arc::new(std::sync::atomic::AtomicBool::new(false));
            let watcher_addr = watcher as usize;
            let free_started_thread = Arc::clone(&free_started);
            let free_done_thread = Arc::clone(&free_done);
            let free_handle = std::thread::spawn(move || {
                free_started_thread.store(true, std::sync::atomic::Ordering::Release);
                let rc = crate::actor::hew_actor_free(watcher_addr as *mut HewActor);
                assert_eq!(rc, 0);
                free_done_thread.store(true, std::sync::atomic::Ordering::Release);
            });

            while !free_started.load(std::sync::atomic::Ordering::Acquire) {
                std::thread::yield_now();
            }

            std::thread::sleep(std::time::Duration::from_millis(50));
            assert!(
                !free_done.load(std::sync::atomic::Ordering::Acquire),
                "hew_actor_free must wait until notify_monitors_on_death releases LIVE_ACTORS"
            );

            release.wait();
            notify.join().unwrap();
            free_handle.join().unwrap();

            assert_eq!(crate::actor::hew_actor_free(target), 0);
        }
    }

    // --- hew_actor_demonitor silent-Ok contract discriminators ---
    //
    // These four tests pin the idempotence invariant that MonitorRef::close()
    // and its Drop impl rely on.  See the doc-comment on hew_actor_demonitor.

    /// (a) Let a MonitorRef-like wrapper leave scope without an explicit close.
    ///     Drop must clear the table entry.
    #[test]
    fn monitor_ref_drop_clears_table_entry() {
        let _g = guard();
        let mut watcher = create_test_actor(50_100);
        let mut target = create_test_actor(50_200);
        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };
        assert_ne!(ref_id, 0, "monitor creation must succeed");

        {
            let _monitor_ref = TestMonitorRef::new(ref_id);
        }

        // Verify: entry is gone from both maps.
        let shard = get_shard_index(50_200);
        monitor_table_for_test()[shard].read_access(|table| {
            assert!(
                !table.ref_to_monitor.contains_key(&ref_id),
                "ref_to_monitor must not contain the removed ref_id"
            );
            let monitors = table.monitors.get(&50_200);
            assert!(
                monitors.is_none_or(std::vec::Vec::is_empty),
                "target's monitor list must be empty after demonitor"
            );
        });
    }

    /// (b) Explicit close followed by the consumed value's Drop must be safe.
    #[test]
    fn monitor_ref_close_then_drop_is_safe() {
        let _g = guard();
        let mut watcher = create_test_actor(51_100);
        let mut target = create_test_actor(51_200);
        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };
        assert_ne!(ref_id, 0);

        TestMonitorRef::new(ref_id).close();

        // Confirm idempotence: the table is clean after both calls.
        let shard = get_shard_index(51_200);
        monitor_table_for_test()[shard].read_access(|table| {
            assert!(
                !table.ref_to_monitor.contains_key(&ref_id),
                "ref_to_monitor must not contain the ref_id after double-demonitor"
            );
            let monitors = table.monitors.get(&51_200);
            assert!(
                monitors.is_none_or(std::vec::Vec::is_empty),
                "target's monitor list must be empty after double-demonitor"
            );
        });
    }

    /// (c) Close after the target actor's monitor entries were swept
    ///     (simulating actor-free path) — still resolves silently.
    #[test]
    fn monitor_ref_close_after_target_freed_ok() {
        let _g = guard();
        let mut watcher = create_test_actor(52_100);
        let mut target = create_test_actor(52_200);
        let watcher_ptr = &raw mut watcher;
        let target_ptr = &raw mut target;

        // SAFETY: Valid stack-allocated test actors.
        let ref_id = unsafe { monitor_for_test(watcher_ptr, target_ptr) };
        assert_ne!(ref_id, 0);

        // Simulate actor-free: sweep all monitor entries for the target.
        remove_all_monitors_for_actor(52_200, target_ptr);

        // The ref_id is now stale — explicit close plus the consumed value's
        // Drop must both remain silent no-ops.
        TestMonitorRef::new(ref_id).close();

        let shard = get_shard_index(52_200);
        monitor_table_for_test()[shard].read_access(|table| {
            assert!(
                !table.ref_to_monitor.contains_key(&ref_id),
                "stale ref_id must remain absent after actor-free close"
            );
            let monitors = table.monitors.get(&52_200);
            assert!(
                monitors.is_none_or(std::vec::Vec::is_empty),
                "target's monitor list must stay empty after actor-free close"
            );
        });
    }

    /// (d) Demonitor with zero or arbitrary invalid `ref_id` values — must be silent no-ops.
    #[test]
    fn demonitor_invalid_ref_id_is_silent_noop() {
        let _g = guard();
        // ref_id == 0: early-return guard.
        hew_actor_demonitor(0);

        // ref_id that was never registered: unknown-id scan path.
        hew_actor_demonitor(u64::MAX);
        hew_actor_demonitor(99_999_999);
    }

    #[test]
    fn independent_runtimes_keep_separate_monitor_tables() {
        let rt_a = Box::new(crate::runtime::RuntimeInner::new(
            crate::scheduler::worker_less_scheduler(),
        ));
        let rt_b = Box::new(crate::runtime::RuntimeInner::new(
            crate::scheduler::worker_less_scheduler(),
        ));
        let token_a = rt_a.live_actors.register_exact_for_test(60_200);
        let token_b = rt_b.live_actors.register_exact_for_test(60_200);

        let mut watcher_a = create_test_actor(60_100);
        let mut target_a = create_test_actor(60_200);
        let mut watcher_b = create_test_actor(60_100);
        let mut target_b = create_test_actor(60_200);

        {
            // SAFETY: rt_a lives for the whole entered scope.
            let _enter = unsafe { crate::runtime::enter(&rt_a) };
            // SAFETY: watcher_a and target_a are valid test actors for the call.
            let ref_a = unsafe { monitor_for_test(&raw mut watcher_a, &raw mut target_a) };
            assert_eq!(ref_a, 1);
        }

        {
            // SAFETY: rt_b lives for the whole entered scope.
            let _enter = unsafe { crate::runtime::enter(&rt_b) };
            // SAFETY: watcher_b and target_b are valid test actors for the call.
            let ref_b = unsafe { monitor_for_test(&raw mut watcher_b, &raw mut target_b) };
            assert_eq!(
                ref_b, 1,
                "each runtime owns an independent monitor reference counter"
            );
        }

        {
            // SAFETY: rt_a lives for the whole entered scope.
            let _enter = unsafe { crate::runtime::enter(&rt_a) };
            notify_monitors_on_death(60_200, HewActorState::Stopped as i32, 0);
        }

        monitor_shard_for_runtime_test(&rt_a, 60_200).read_access(|shard| {
            assert!(
                !shard.monitors.contains_key(&60_200),
                "runtime A notification removes only runtime A's monitor"
            );
            assert!(
                shard.terminal_reasons.contains_key(&60_200),
                "runtime A records only its own terminal sweep"
            );
        });
        monitor_shard_for_runtime_test(&rt_b, 60_200).read_access(|shard| {
            assert_eq!(
                shard.monitors.get(&60_200).map(Vec::len),
                Some(1),
                "runtime B's monitor with the same actor id must not be cross-notified"
            );
            assert!(
                !shard.terminal_reasons.contains_key(&60_200),
                "runtime B must not inherit runtime A's terminal reason"
            );
        });
        rt_a.live_actors.retire_exact_for_test(token_a);
        rt_b.live_actors.retire_exact_for_test(token_b);
    }

    /// Death-path monitor reads must tolerate a missing runtime, exactly as the
    /// old process-global table did. `hew_actor_trap` reaches
    /// `notify_monitors_on_death` (and the free path reaches
    /// `remove_all_monitors_for_actor`) without an installed runtime in the
    /// supervisor-cascade unit tests; the fail-closed `monitor_state` resolver
    /// would abort there. With no runtime there is no table and thus no monitors
    /// to sweep, so both calls must be silent no-ops rather than panicking.
    #[test]
    fn death_path_tolerates_no_runtime() {
        // Exclude every test that installs a runtime, and install none.
        let _lock = crate::scheduler::SchedTestLock::acquire();
        assert!(
            crate::runtime::rt_default().is_none(),
            "test requires the runtime slot to be empty"
        );
        notify_monitors_on_death(70_200, HewActorState::Crashed as i32, 0);

        let actor = create_test_actor(70_200);
        let ptr = (&raw const actor).cast_mut();
        remove_all_monitors_for_actor(70_200, ptr);
    }

    /// With a runtime installed the death path resolves the per-runtime table
    /// and records the terminal sweep there — confirming the deglobalization is
    /// intact and the no-runtime tolerance did not flatten it back to a no-op.
    #[test]
    fn death_path_with_runtime_records_terminal_reason() {
        let rt = Box::new(crate::runtime::RuntimeInner::new(
            crate::scheduler::worker_less_scheduler(),
        ));
        // SAFETY: rt lives for the whole entered scope.
        let _enter = unsafe { crate::runtime::enter(&rt) };
        let token = rt.live_actors.register_exact_for_test(71_200);

        let crash = crate::internal::types::HEW_TRAP_HEAP_EXCEEDED;
        notify_monitors_on_death(71_200, HewActorState::Crashed as i32, crash);

        monitor_shard_for_runtime_test(&rt, 71_200).read_access(|shard| {
            assert_eq!(
                shard.terminal_reasons.get(&71_200).copied(),
                Some(TerminalMonitorReason {
                    state: HewActorState::Crashed as i32,
                    crash_kind: crate::internal::types::CrashKind::HeapExceeded
                        .tag()
                        .cast_unsigned(),
                    end: crate::internal::types::ActorEndReason::Crashed,
                    code: crash,
                }),
                "the installed runtime's monitor table must record the terminal sweep"
            );
        });
        rt.live_actors.retire_exact_for_test(token);
    }

    #[test]
    fn actor_churn_reclaims_terminal_causes_after_the_last_value() {
        let _guard = crate::runtime_test_guard();
        let state = monitor_state();
        // SAFETY: empty state and a no-op dispatch define an idle test-owned actor.
        let held =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: this test owns each idle actor and its retained identity.
        let (held_id, token) = unsafe { ((*held).id, (*held).local_pid_id) };
        crate::lifetime::local_handles::hew_actor_handle_retain(token);
        notify_monitors_on_death(held_id, HewActorState::Crashed as i32, 1);
        // SAFETY: held is idle, test-owned and undispatched.
        assert_eq!(unsafe { crate::actor::hew_actor_free(held) }, 0);

        for _ in 0..256 {
            // SAFETY: empty state and no-op dispatch are valid, unscheduled spawns.
            let actor = unsafe {
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch))
            };
            // SAFETY: the actor is live and owned by this test.
            let actor_id = unsafe { (*actor).id };
            notify_monitors_on_death(actor_id, HewActorState::Stopped as i32, 0);
            // SAFETY: actor is idle, test-owned and undispatched.
            assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
        }
        let terminal_count = || {
            state
                .table
                .iter()
                .map(|table| table.read_access(|shard| shard.terminal_reasons.len()))
                .sum::<usize>()
        };
        assert_eq!(terminal_count(), 1);
        state.table[get_shard_index(held_id)].read_access(|shard| {
            assert_eq!(
                shard.terminal_reasons[&held_id].end,
                crate::internal::types::ActorEndReason::Crashed
            );
        });
        crate::lifetime::local_handles::hew_actor_handle_release(token);
        assert_eq!(terminal_count(), 0);
        // A terminal publication racing after retirement cannot restore history.
        notify_monitors_on_death(held_id, HewActorState::Crashed as i32, 1);
        assert_eq!(terminal_count(), 0);
    }

    fn remote_location(byte: u8, slot: u64, incarnation: u32) -> Location {
        Location::direct(NodeId::from_bytes([byte; 16]), slot, incarnation).unwrap()
    }

    #[test]
    fn remote_down_retains_terminated_reason_across_wire() {
        let target = remote_location(7, 13, 2);
        let payload = crate::envelope::MonitorDownPayload {
            ref_id: 41,
            target,
            reason: HewActorState::Stopped as i32,
            end_reason: crate::internal::types::ActorEndReason::Terminated as u8,
            crash_kind: 0,
            fault_code: None,
            close_fault: None,
        };
        let bytes = crate::envelope::encode_monitor_down_payload(&payload).unwrap();
        let decoded = crate::envelope::decode_monitor_down_payload(&bytes).unwrap();
        let down = HewDownMessage::remote(
            decoded.ref_id,
            decoded.target,
            decoded.crash_kind.cast_unsigned(),
            decoded.end_reason,
        );
        assert_eq!(down.reason_kind, DOWN_REASON_TERMINATED);
        assert_eq!(down.crash_kind, 0);
    }

    #[test]
    fn down_reason_try_from_matches_actor_end_and_remote_wire_discriminants() {
        use crate::internal::types::ActorEndReason;

        assert_eq!(
            DownReason::try_from(ActorEndReason::Stopped as u8),
            Ok(DownReason::Stopped)
        );
        assert_eq!(
            DownReason::try_from(ActorEndReason::Terminated as u8),
            Ok(DownReason::Terminated)
        );
        assert_eq!(
            DownReason::try_from(ActorEndReason::Crashed as u8),
            Ok(DownReason::Crashed)
        );
        assert_eq!(
            DownReason::try_from(DownReason::MonitorLost as u8),
            Ok(DownReason::MonitorLost)
        );
        assert_eq!(
            DownReason::try_from(DownReason::LocalShutdown as u8),
            Ok(DownReason::LocalShutdown)
        );
        assert_eq!(DownReason::try_from(5u8), Err(5u8));
        assert_eq!(DownReason::try_from(5u32), Err(5u32));
        assert_eq!(DownReason::try_from(u8::MAX), Err(u8::MAX));

        let target = remote_location(9, 4, 1);
        let crashed = HewDownMessage::remote(1, target, 77, DownReason::Crashed as u8);
        assert_eq!(crashed.reason_kind, DOWN_REASON_CRASHED);
        assert_eq!(crashed.crash_kind, 77);

        let shutdown = HewDownMessage::remote(2, target, 77, DownReason::LocalShutdown as u8);
        assert_eq!(shutdown.reason_kind, DOWN_REASON_LOCAL_SHUTDOWN);
        assert_eq!(shutdown.crash_kind, 0);

        let unknown = HewDownMessage::remote(3, target, 77, 99);
        assert_eq!(unknown.reason_kind, DOWN_REASON_MONITOR_LOST);
        assert_eq!(unknown.crash_kind, 0);
    }

    #[test]
    fn observation_id_allocator_issues_max_then_exhausts_without_table_mutation() {
        let state = MonitorState::new();
        state.ref_counter.store(u64::MAX - 1, Ordering::Release);
        let first = state
            .register_remote_monitor(remote_location(1, 10, 1), 20)
            .expect("u64::MAX - 1 remains a valid nonzero id");
        let second = state
            .register_link_watcher(remote_location(1, 11, 1), 21, 3)
            .expect("u64::MAX remains a valid nonzero id");
        assert_eq!(first, u64::MAX - 1);
        assert_eq!(second, u64::MAX);
        assert_ne!(first, 0);
        assert_ne!(second, 0);
        assert_eq!(state.pending_observation_count(), 2);

        assert_eq!(
            state.register_remote_monitor(remote_location(1, 12, 1), 22),
            None
        );
        assert_eq!(state.ref_counter.load(Ordering::Acquire), u64::MAX);
        assert!(state.ref_exhausted.load(Ordering::Acquire));
        assert_eq!(state.pending_observation_count(), 2);
    }

    #[test]
    fn remote_monitor_claim_is_exactly_once_and_rejects_stale_incarnation() {
        let state = MonitorState::new();
        let target = remote_location(2, 10, 7);
        let stale_target = remote_location(2, 10, 6);
        let monitor_id = state
            .register_remote_monitor(target, 20)
            .expect("monitor id");

        assert!(state
            .deliver_monitor_to_ref(monitor_id, stale_target)
            .is_none());
        assert_eq!(state.pending_observation_count(), 1);

        let down = state
            .deliver_monitor_to_ref(monitor_id, target)
            .expect("matching terminal claim");
        assert_eq!(down.monitor_id, monitor_id);
        assert_eq!(down.watcher_actor_id, 20);
        assert_eq!(down.target, target);
        assert!(state.deliver_monitor_to_ref(monitor_id, target).is_none());
        assert_eq!(state.pending_observation_count(), 0);
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn member_dead_claims_only_monitor_observations_for_its_publication() {
        let state = MonitorState::new();
        let node = NodeId::from_bytes([7; 16]);
        let old_target = Location::direct(node, 13, 1).unwrap();
        let new_target = Location::direct(node, 13, 1).unwrap();
        for (id, target, publication) in [(41, old_target, 10), (42, new_target, 20)] {
            state.insert_admitted_observation(
                id,
                target,
                WatcherAction::Monitor {
                    watcher_actor_id: 99,
                },
                ObservationAuthority {
                    grant: 1,
                    publication,
                    watcher: remote_location(8, 99, 1),
                },
                None,
            );
        }

        let retired = state.take_monitor_downs_for_owner(node, 1, 10);
        assert_eq!(retired.len(), 1);
        assert_eq!(retired[0].monitor_id, 41);
        assert_eq!(retired[0].target, old_target);
        assert_eq!(state.pending_observation_count(), 1);

        let successor = state.take_monitor_downs_for_owner(node, 1, 20);
        assert_eq!(successor.len(), 1);
        assert_eq!(successor[0].monitor_id, 42);
        assert_eq!(successor[0].target, new_target);
        assert_eq!(state.pending_observation_count(), 0);
    }

    /// A dropped publication's observations wait for a ruling: a same-session
    /// return moves exactly them to the new publication, which then admits
    /// their terminal notices, while another session's observations stay put.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn held_observations_move_to_the_returning_session_only() {
        let state = MonitorState::new();
        let node = NodeId::from_bytes([7; 16]);
        let held = Location::direct(node, 13, 1).unwrap();
        let other_session = Location::direct(node, 14, 2).unwrap();
        for (id, target, publication, action) in [
            (
                41,
                held,
                10,
                WatcherAction::Monitor {
                    watcher_actor_id: 99,
                },
            ),
            (
                42,
                held,
                10,
                WatcherAction::Link {
                    local_actor_id: 98,
                    policy_tag: 3,
                },
            ),
            (
                43,
                other_session,
                30,
                WatcherAction::Monitor {
                    watcher_actor_id: 97,
                },
            ),
        ] {
            state.insert_admitted_observation(
                id,
                target,
                action,
                ObservationAuthority {
                    grant: 1,
                    publication,
                    watcher: remote_location(8, 99, 1),
                },
                None,
            );
        }
        state.set_peer_ref(42, 77);
        state.hold_owner(node, 1, 10);
        // A terminal notice on the new publication is admitted before the
        // rebind lands, since the held publication covers it.
        assert!(state.permits_terminal(41, held, 20));
        assert!(!state.permits_terminal(43, other_session, 20));

        let mut resumed = state.resume_held_owner(node, 1, 20);
        resumed.sort_by_key(|observation| observation.ref_id);
        assert_eq!(resumed.len(), 2);
        assert_eq!(resumed[0].ref_id, 41);
        assert_eq!(resumed[0].link_policy, None);
        assert_eq!(resumed[0].local_actor_id, 99);
        assert_eq!(resumed[1].ref_id, 42);
        assert_eq!(resumed[1].link_policy, Some(3));
        assert_eq!(resumed[1].peer_ref, 77);
        assert!(resumed
            .iter()
            .all(|observation| observation.authority.publication == 20));
        // Nothing stays held, and the old publication no longer owns them.
        assert!(state.take_held_owner(node, 1).is_empty());
        assert!(state.take_monitor_downs_for_owner(node, 1, 10).is_empty());
        assert_eq!(state.take_monitor_downs_for_owner(node, 1, 20).len(), 1);
        assert_eq!(state.take_monitor_downs_for_owner(node, 2, 30).len(), 1);
    }

    /// A peer that registers its end of a link again learns how this end went,
    /// and only when it names the link it had.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn an_ended_link_answers_the_peer_that_held_it() {
        let state = MonitorState::new();
        let peer = remote_location(9, 5, 1);
        let mut request = crate::envelope::LinkReqPayload {
            grant_id: 6,
            reciprocal_ref: 0,
            linker: peer,
            ref_id: 70,
            target: remote_location(8, 99, 1),
            policy_tag: 3,
            reciprocate: 0,
            setup_id: 1,
        };
        for (id, actor) in [(41, 98), (42, 99)] {
            state.insert_admitted_observation(
                id,
                peer,
                WatcherAction::Link {
                    local_actor_id: actor,
                    policy_tag: 3,
                },
                ObservationAuthority {
                    grant: 6,
                    publication: 10,
                    watcher: request.target,
                },
                None,
            );
        }
        request.reciprocal_ref = 41;
        assert_eq!(state.ended_link(&request), None);
        let crash =
            TerminalMonitorReason::new(crate::internal::types::ActorEndReason::Crashed, 212);
        state.remember_link_ends(98, crash);
        state.remove_imported_links(99, peer);
        let end = |request: &_| state.ended_link(request).map(|end| end.reason);
        assert_eq!(end(&request), Some(crash));
        request.reciprocal_ref = 42;
        assert_eq!(end(&request), Some(TerminalMonitorReason::stopped()));
        request.linker = remote_location(7, 5, 1);
        assert_eq!(end(&request), None);
        request.linker = peer;
        request.grant_id = 7;
        assert_eq!(end(&request), None);
    }

    /// A new session of the peer ends every held publication of its earlier
    /// sessions and leaves the new session's alone.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_new_session_releases_only_earlier_held_sessions() {
        let state = MonitorState::new();
        let node = NodeId::from_bytes([9; 16]);
        state.hold_owner(node, 1, 10);
        state.hold_owner(node, 1, 11);
        state.hold_owner(node, 2, 20);
        let mut earlier = state.take_held_other_sessions(node, 2);
        earlier.sort_unstable();
        assert_eq!(earlier, vec![(1, 10), (1, 11)]);
        assert_eq!(state.take_held_owner(node, 2), vec![20]);
    }

    /// A resume onto a publication that has itself dropped moves nothing and
    /// leaves the session's holds for its next publication.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn a_resume_onto_a_dropped_publication_leaves_everything_held() {
        let state = MonitorState::new();
        let node = NodeId::from_bytes([10; 16]);
        state.insert_admitted_observation(
            51,
            Location::direct(node, 13, 1).unwrap(),
            WatcherAction::Monitor {
                watcher_actor_id: 98,
            },
            ObservationAuthority {
                grant: 1,
                publication: 10,
                watcher: remote_location(8, 99, 1),
            },
            None,
        );
        state.hold_owner(node, 1, 10);
        state.hold_owner(node, 1, 20);
        assert!(state.resume_held_owner(node, 1, 20).is_empty());
        let resumed = state.resume_held_owner(node, 1, 30);
        assert_eq!(resumed.len(), 1);
        assert_eq!(resumed[0].ref_id, 51);
        assert_eq!(resumed[0].authority.publication, 30);
    }

    #[test]
    fn close_wins_over_later_remote_terminal_delivery() {
        let state = MonitorState::new();
        let target = remote_location(3, 11, 8);
        let monitor_id = state
            .register_remote_monitor(target, 21)
            .expect("monitor id");

        assert_eq!(state.remove_remote_observation(monitor_id), Some(target));
        assert!(state.deliver_monitor_to_ref(monitor_id, target).is_none());
    }

    #[test]
    fn remote_link_terminal_claim_is_exactly_once() {
        let state = MonitorState::new();
        let target = remote_location(5, 13, 3);
        let link_id = state
            .register_link_watcher(target, 24, 3)
            .expect("link observation id");

        let down = state
            .deliver_link_down_to_ref(link_id, target, 200, DownReason::Crashed as u32, 1)
            .expect("link terminal claim");
        assert_eq!(down.local_actor_id, 24);
        assert_eq!(down.target, target);
        assert_eq!(down.reason, 200);
        assert_eq!(down.end_reason, DownReason::Crashed as u32);
        assert_eq!(down.crash_kind, 1);
        assert_eq!(down.policy_tag, 3);
        assert_eq!(
            state.deliver_link_down_to_ref(link_id, target, 200, DownReason::Crashed as u32, 1),
            None
        );
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn remote_link_wire_notice_preserves_target_and_class_once() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: this test owns an empty actor without scheduler workers.
        unsafe {
            let watcher =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            assert!(!watcher.is_null());
            (*watcher)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            let target = remote_location(9, 73, 6);
            let id = monitor_state()
                .register_link_watcher(target, (*watcher).id, 3)
                .unwrap();
            let payload = crate::envelope::MonitorDownPayload {
                ref_id: id,
                target,
                reason: HewActorState::Crashed as i32,
                end_reason: crate::internal::types::ActorEndReason::Crashed as u8,
                crash_kind: crate::internal::types::CrashKind::HeapExceeded.tag(),
                fault_code: Some(crate::internal::types::HEW_TRAP_HEAP_EXCEEDED),
                close_fault: None,
            };
            let bytes = crate::envelope::encode_terminal_payload(&payload, true).unwrap();
            let decoded = crate::envelope::decode_terminal_payload(&bytes, true).unwrap();
            let mailbox = (*watcher).mailbox.cast::<mailbox::HewMailbox>();
            crate::hew_node::handle_inbound_link_down(
                id,
                remote_location(9, 73, 5),
                decoded.fault_code.unwrap(),
                u32::from(decoded.end_reason),
                decoded.crash_kind,
            );
            assert!(mailbox::hew_mailbox_try_recv_sys(mailbox).is_null());
            for _ in 0..2 {
                crate::hew_node::handle_inbound_link_down(
                    decoded.ref_id,
                    decoded.target,
                    decoded.fault_code.unwrap(),
                    u32::from(decoded.end_reason),
                    decoded.crash_kind,
                );
            }
            let node = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, HewSysMsg::Exit.as_i32());
            let exit = &*((*node).data.cast::<crate::link::ExitMessage>());
            assert_eq!(exit.target, HewNotificationTarget::remote(target));
            assert_eq!(exit.reason, crate::internal::types::HEW_TRAP_HEAP_EXCEEDED);
            assert_eq!(exit.end_reason, DownReason::Crashed as u32);
            assert_eq!(
                exit.crash_kind,
                crate::internal::types::CrashKind::HeapExceeded.tag()
            );
            mailbox::hew_msg_node_free(node);
            assert!(mailbox::hew_mailbox_try_recv_sys(mailbox).is_null());
            (*watcher)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        }
    }

    /// The peer's crash notice has been taken off the wire and `unlink` runs
    /// before or after its exit is queued.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn unlink_cancels_a_remote_exit_already_taken_from_the_registry() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: this test owns an empty actor without scheduler workers.
        unsafe {
            let watcher =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            (*watcher)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            let watcher_id = (*watcher).id;
            let mailbox = (*watcher).mailbox.cast::<mailbox::HewMailbox>();
            let target = remote_location(9, 73, 6);
            for (unlink_before_send, unlink_after_send) in
                [(true, false), (false, true), (false, false)]
            {
                let state = monitor_state();
                let id = state.register_link_watcher(target, watcher_id, 3).unwrap();
                let down = state
                    .deliver_link_down_to_ref(id, target, 200, DownReason::Crashed as u32, 1)
                    .expect("the link is registered");
                if unlink_before_send {
                    state.remove_imported_links(watcher_id, target);
                }
                assert!(crate::link::deliver_cross_node_link_exit(
                    down.local_actor_id,
                    down.target,
                    down.reason,
                    down.end_reason,
                    down.policy_tag,
                    down.crash_kind,
                ));
                if unlink_after_send {
                    state.remove_imported_links(watcher_id, target);
                }
                let node = mailbox::hew_mailbox_try_recv_sys(mailbox);
                assert!(!node.is_null());
                mailbox::hew_msg_node_free(node);
                assert_eq!(
                    crate::link::claim_exit(watcher_id, HewNotificationTarget::remote(target)),
                    !unlink_before_send && !unlink_after_send
                );
            }
            (*watcher)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        }
    }

    #[test]
    fn shutdown_claims_all_remote_monitor_and_link_observations() {
        let state = MonitorState::new();
        state
            .register_remote_monitor(remote_location(6, 60, 1), 70)
            .expect("monitor observation");
        state
            .register_link_watcher(remote_location(7, 80, 1), 90, 2)
            .expect("link observation");

        state.drain_remote_observations_for_shutdown();
        state.drain_remote_observations_for_shutdown();

        assert_eq!(state.pending_observation_count(), 0);
    }
    #[test]
    fn reciprocal_setup_requires_the_exact_live_publication_and_cancels_in_either_order() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: the test owns this actor and sends it no executable messages.
        let actor =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: the actor remains live throughout its observation registrations.
        let actor_id = unsafe { (*actor).id };
        // SAFETY: this fixture retains the same actor until all registrations retire.
        let selected = unsafe { ActorIncarnation::of(actor) };
        let local = remote_location(91, crate::pid::hew_pid_serial(actor_id), 1);
        let remote = remote_location(92, 11, 3);
        let state = monitor_state();
        for cancel_first in [false, true] {
            let id = state.next_observation_id().unwrap();
            state.insert_admitted_observation(
                id,
                remote,
                WatcherAction::Link {
                    local_actor_id: actor_id,
                    policy_tag: 3,
                },
                ObservationAuthority {
                    grant: 7,
                    publication: 17,
                    watcher: local,
                },
                None,
            );
            let reciprocal = crate::envelope::LinkReqPayload {
                grant_id: 7,
                reciprocal_ref: id,
                linker: remote,
                ref_id: 99,
                target: local,
                policy_tag: 3,
                reciprocate: 0,
                setup_id: 101,
            };
            assert!(state.permits_terminal(id, remote, 17));
            assert!(!state.permits_terminal(id, remote, 18));
            assert!(state.permits_reciprocal(&reciprocal, 17));
            assert!(!state.permits_reciprocal(&reciprocal, 18));
            for malformed in [
                crate::envelope::LinkReqPayload {
                    grant_id: 8,
                    ..reciprocal.clone()
                },
                crate::envelope::LinkReqPayload {
                    reciprocal_ref: id + 1,
                    ..reciprocal.clone()
                },
                crate::envelope::LinkReqPayload {
                    policy_tag: 0,
                    ..reciprocal.clone()
                },
                crate::envelope::LinkReqPayload {
                    target: remote_location(91, 999, 1),
                    ..reciprocal.clone()
                },
                crate::envelope::LinkReqPayload {
                    linker: remote_location(92, 12, 3),
                    ..reciprocal.clone()
                },
            ] {
                assert_eq!(
                    state.register_reciprocal_watcher(selected, &malformed, 17),
                    RemoteWatcherSetup::Refused
                );
            }
            if cancel_first {
                state.remove_remote_observation(id);
            }
            assert_eq!(
                state.register_reciprocal_watcher(selected, &reciprocal, 17),
                if cancel_first {
                    RemoteWatcherSetup::Refused
                } else {
                    RemoteWatcherSetup::Registered
                }
            );
            if !cancel_first {
                state.remove_remote_observation(id);
            }
            assert!(state
                .take_remote_watchers(crate::pid::hew_pid_serial(actor_id))
                .is_empty());
        }
        // SAFETY: both cancellation orders retired every observation of this actor.
        assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
    }

    #[test]
    fn remote_role_registration_retracts_by_semantic_destination_and_publication() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: the test exclusively owns this message-free actor.
        let actor =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: the allocation remains live until both registrations retire.
        let selected = unsafe { ActorIncarnation::of(actor) };
        let watcher = remote_location(93, 19, 1);
        let role = Location::role(watcher.node(), (1_u64 << 60) + 7, 1).unwrap();
        let direct = Location::direct(role.node(), role.target().id(), 1).unwrap();
        let state = monitor_state();
        for destination in [role, direct] {
            assert_eq!(
                state.register_admitted_watcher(selected, destination, watcher, 7, false, 17, 0),
                RemoteWatcherSetup::Registered,
            );
        }
        state.retract_admitted_watcher(role, watcher, 7, 18);
        let retained = state.take_remote_watchers(crate::pid::hew_pid_serial(selected.actor_id()));
        assert_eq!(retained.len(), 2);
        assert!(retained.iter().any(|entry| entry.destination == role));
        for destination in [role, direct] {
            assert_eq!(
                state.register_admitted_watcher(selected, destination, watcher, 7, false, 17, 0),
                RemoteWatcherSetup::Registered,
            );
        }
        state.retract_admitted_watcher(role, watcher, 7, 17);
        let remaining = state.take_remote_watchers(crate::pid::hew_pid_serial(selected.actor_id()));
        assert_eq!(remaining.len(), 1);
        assert_eq!(remaining[0].destination, direct);
        let target = HewNotificationTarget::remote(role);
        assert_eq!(target.kind, DOWN_TARGET_REMOTE_ROLE);
        assert_eq!(target.slot, (1_u64 << 60) + 7);
        assert_eq!(target.session_incarnation, role.incarnation());
        assert_eq!(target.remote_location(), Some(role));
        assert_eq!(
            HewNotificationTarget::remote(direct).remote_location(),
            Some(direct)
        );
        assert_eq!(
            HewNotificationTarget::local(selected.actor_id()).remote_location(),
            None
        );
        // SAFETY: both selected registrations have retired and no messages were sent.
        assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
    }

    #[test]
    fn an_observation_made_during_cleanup_hears_how_the_cleanup_ended() {
        let _guard = crate::runtime_test_guard();
        crate::exit_status::reset_process_exit_status();
        // SAFETY: this test exclusively owns a message-free actor allocation.
        let actor =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        let native = crate::actor_native::NativeActor::default();
        let completion = native.completion.clone();
        // SAFETY: no scheduler activation borrows this fixture's actor.
        unsafe {
            (*actor).native = Some(native);
            (*actor)
                .actor_state
                .store(HewActorState::Stopped as i32, Ordering::Release);
            let state = monitor_state();
            let watcher = remote_location(93, 19, 1);
            let destination = remote_location(94, crate::pid::hew_pid_serial((*actor).id), 1);
            assert_eq!(
                state.register_admitted_watcher(
                    ActorIncarnation::of(actor),
                    destination,
                    watcher,
                    1,
                    false,
                    17,
                    0
                ),
                RemoteWatcherSetup::Registered
            );
            state.remove_remote_watcher(destination, watcher, 1);
            let local = crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            // Keep the DOWN in the mailbox instead of dispatching it.
            (*local)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            let mut id = 0;
            assert_eq!(hew_actor_monitor(local, actor, &raw mut id), 0);
            let mailbox = (*local).mailbox.cast::<mailbox::HewMailbox>();
            assert!(
                mailbox::hew_mailbox_try_recv_sys(mailbox).is_null(),
                "the actor has yet to end"
            );
            completion.retain_close_fault(crate::fault::HewFault::with_message(
                212,
                "late cleanup failure".into(),
            ));
            crate::actor_native::finish_actor_terminal(&*actor, HewActorState::Stopped as i32);
            let down = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!down.is_null(), "the end reaches the monitor");
            assert_eq!(
                (*(*down).data.cast::<HewDownMessage>()).reason_kind,
                DOWN_REASON_CRASHED
            );
            mailbox::hew_msg_node_free(down);
            assert_eq!(
                state.register_admitted_watcher(
                    ActorIncarnation::of(actor),
                    destination,
                    watcher,
                    2,
                    false,
                    17,
                    0
                ),
                RemoteWatcherSetup::Terminal(RemoteTerminal {
                    reason: TerminalMonitorReason::new(
                        crate::internal::types::ActorEndReason::Crashed,
                        212
                    ),
                    close_fault: Some((212, "late cleanup failure".into())),
                }),
            );
            (*local)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert_eq!(crate::actor::hew_actor_free(local), 0);
            assert_eq!(crate::actor::hew_actor_free(actor), 0);
        }
        crate::exit_status::reset_process_exit_status();
    }

    /// A C host frees an actor that something monitors.
    #[test]
    fn a_monitor_hears_the_end_of_an_actor_that_its_host_frees() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: this test exclusively owns both message-free actors.
        unsafe {
            let actor = crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            (*actor).native = Some(crate::actor_native::NativeActor::default());
            let watcher =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            // Keep the DOWN in the mailbox instead of dispatching it.
            (*watcher)
                .actor_state
                .store(HewActorState::Runnable as i32, Ordering::Release);
            let mut id = 0;
            assert_eq!(hew_actor_monitor(watcher, actor, &raw mut id), 0);
            assert_eq!(crate::actor::hew_actor_free(actor), 0);
            let mailbox = (*watcher).mailbox.cast::<mailbox::HewMailbox>();
            let down = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!down.is_null(), "the end reaches the monitor");
            let notice = &*(*down).data.cast::<HewDownMessage>();
            assert_eq!(
                (notice.monitor_id, notice.reason_kind),
                (id, DownReason::Stopped as u32)
            );
            mailbox::hew_msg_node_free(down);
            assert!(!has_monitor_ref_in_any_index(id));
            (*watcher)
                .actor_state
                .store(HewActorState::Idle as i32, Ordering::Release);
            assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        }
    }

    #[test]
    fn wave4a_native_actor_monitor_null_out_fails_closed() {
        // SAFETY: explicit null `out_monitor_id` must return an error without dereferencing.
        unsafe {
            assert_eq!(
                hew_native_actor_monitor(HewLocalPidId::INVALID, std::ptr::null_mut()),
                -crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED
            );
            assert_eq!(register_local_monitor(1, 2, None, std::ptr::null_mut()), -1);
        }
    }
}
