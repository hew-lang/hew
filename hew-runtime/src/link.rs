//! Actor links implementation for fail-together semantics.
//!
//! In Erlang-style actor systems, links are bidirectional: when one linked
//! actor crashes, all linked actors also crash (unless they are trapping exits).
//! This module implements the link table and crash propagation logic. A link
//! reports crashes only: a clean stop or termination sends nothing, whether it
//! happens before or after the link is made (spec 5.7.1).

use std::collections::HashMap;
use std::ffi::c_void;
use std::sync::LazyLock;
#[cfg(test)]
use std::sync::{Arc, Barrier, Mutex};

use crate::actor::HewActor;
use crate::internal::types::HewActorState;
use crate::lifetime::live_actors::{pin_actor_by_id, pin_incarnation};
use crate::lifetime::local_handles::{resolve_current_actor, HewLocalPidId};
use crate::lifetime::PoisonSafeRw;
#[cfg(test)]
use crate::mailbox;
use crate::mailbox_header::HewSysMsg;

/// Number of shards for link table to reduce contention.
const LINK_SHARDS: usize = 16;

/// Entry in the link table mapping `actor_id` -> linked actors.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LinkedActorEntry {
    /// Stable actor incarnation identity used for liveness lookup.
    linked_actor_id: u64,
}

/// Entry in the link table mapping `actor_id` -> linked actors.
#[derive(Debug)]
struct LinkShard {
    /// Maps `actor_id` to Vec of actors linked to that actor.
    links: HashMap<u64, Vec<LinkedActorEntry>>,
}

/// Global sharded link table.
/// We use `PoisonSafeRw` (instead of a raw `RwLock`) intentionally: link state
/// must remain recoverable even if a panic poisons a lock while mutating a shard.
/// The runtime's poison-recovery discipline is to continue operating with
/// conservatively recovered state rather than cascading a poisoning failure,
/// consistent with the rationale documented in `poison_safe.rs`.
static LINK_TABLE: LazyLock<[PoisonSafeRw<LinkShard>; LINK_SHARDS]> = LazyLock::new(|| {
    std::array::from_fn(|_| {
        PoisonSafeRw::new(LinkShard {
            links: HashMap::new(),
        })
    })
});

/// Get shard index for an actor ID.
fn get_shard_index(actor_id: u64) -> usize {
    #[expect(
        clippy::cast_possible_truncation,
        reason = "shard index is bounded by LINK_SHARDS (16)"
    )]
    {
        (actor_id as usize) % LINK_SHARDS
    }
}

/// Create a bidirectional link between two actors.
///
/// # Safety
///
/// Both `a` and `b` must be valid pointers to [`HewActor`] structs.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_link(a: *mut HewActor, b: *mut HewActor) {
    if a.is_null() || b.is_null() || a == b {
        return;
    }

    // SAFETY: Caller guarantees `a` is a valid pointer.
    let actor_a = unsafe { &*a };
    // SAFETY: Caller guarantees `b` is a valid pointer.
    let actor_b = unsafe { &*b };

    let id_a = actor_a.id;
    let id_b = actor_b.id;
    match register_link(actor_a, actor_b) {
        (LinkedEnd::Crashed(reason), LinkedEnd::Running, _) => {
            send_exit_signal(id_b, id_a, reason);
        }
        (LinkedEnd::Running, LinkedEnd::Crashed(reason), _) => {
            send_exit_signal(id_a, id_b, reason);
        }
        _ => {}
    }
}

/// What a link observes of one side: still running, ended cleanly (which a
/// link does not report), or crashed with its code.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LinkedEnd {
    Running,
    Clean,
    Crashed(i32),
}

/// The single registration authority orders both shard locks and samples
/// terminal state under those locks before publishing either direction. A
/// link is installed only while both sides run.
fn register_link(actor_a: &HewActor, actor_b: &HewActor) -> (LinkedEnd, LinkedEnd, bool) {
    let id_a = actor_a.id;
    let id_b = actor_b.id;
    let shard_index_a = get_shard_index(id_a);
    let shard_index_b = get_shard_index(id_b);

    let result = match shard_index_a.cmp(&shard_index_b) {
        std::cmp::Ordering::Equal => LINK_TABLE[shard_index_a].access(|shard| {
            let (a_end, b_end) = (linked_end(actor_a), linked_end(actor_b));
            let inserted = a_end == LinkedEnd::Running && b_end == LinkedEnd::Running && {
                let inserted = add_link_locked(shard, id_a, id_b);
                add_link_locked(shard, id_b, id_a);
                inserted
            };
            (a_end, b_end, inserted)
        }),
        std::cmp::Ordering::Less => LINK_TABLE[shard_index_a].access(|shard_a| {
            LINK_TABLE[shard_index_b].access(|shard_b| {
                let (a_end, b_end) = (linked_end(actor_a), linked_end(actor_b));
                let inserted = a_end == LinkedEnd::Running && b_end == LinkedEnd::Running && {
                    let inserted = add_link_locked(shard_a, id_a, id_b);
                    add_link_locked(shard_b, id_b, id_a);
                    inserted
                };
                (a_end, b_end, inserted)
            })
        }),
        std::cmp::Ordering::Greater => LINK_TABLE[shard_index_b].access(|shard_b| {
            LINK_TABLE[shard_index_a].access(|shard_a| {
                let (a_end, b_end) = (linked_end(actor_a), linked_end(actor_b));
                let inserted = a_end == LinkedEnd::Running && b_end == LinkedEnd::Running && {
                    let inserted = add_link_locked(shard_a, id_a, id_b);
                    add_link_locked(shard_b, id_b, id_a);
                    inserted
                };
                (a_end, b_end, inserted)
            })
        }),
    };
    if result.2 {
        crate::tracing::record_substrate_event(id_a, crate::tracing::SPAN_LINK_CREATED, 0);
    }
    result
}

/// Link the current actor to a local target. Status zero is `Ok`; a target
/// that already crashed, including a retired incarnation or the last occupant
/// of a vacant role, answers with its crash at once, and one that ended
/// cleanly answers with nothing, as if it had ended after the call.
/// [`crate::monitor::HEW_OBSERVATION_NO_CONTEXT`] means no current actor; a
/// negative status is a logical fault code.
#[no_mangle]
pub extern "C" fn hew_native_actor_link(target: HewLocalPidId) -> i32 {
    link_actor_for_observation(target).0
}

/// Return only a newly installed link's selected incarnation. Cancelling an
/// untaken operation must not remove a link that already existed.
pub(crate) fn link_actor_for_observation(target: HewLocalPidId) -> (i32, Option<u64>) {
    let current = crate::actor::hew_actor_self();
    if current.is_null() {
        return (crate::monitor::HEW_OBSERVATION_NO_CONTEXT, None);
    }
    let Some(target) = crate::lifetime::local_handles::resolve_current_observed_target(target)
    else {
        return (-crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED, None);
    };
    // SAFETY: the current activation owns its actor allocation.
    let current = unsafe { &*current };
    match target {
        crate::lifetime::local_handles::ObservedActorTarget::Actor(target) => {
            let target_id = target.actor_id();
            if current.id == target_id {
                return (0, None);
            }
            let Some(target) = pin_incarnation(target) else {
                // A retired incarnation answers with the end its identity
                // recorded; a clean free records nothing to report.
                if let Some(reason) = crate::monitor::recorded_end(target_id)
                    .and_then(crate::monitor::TerminalMonitorReason::link_crash)
                {
                    send_exit_signal(current.id, target_id, reason);
                }
                return (0, None);
            };
            (0, link_current_to(current, target.actor()))
        }
        crate::lifetime::local_handles::ObservedActorTarget::Role { token, .. } => {
            for _ in 0..2 {
                let target = match crate::supervisor::current_actor_role(token) {
                    crate::supervisor::RoleOccupant::Occupied(target) => target,
                    crate::supervisor::RoleOccupant::Vacant(last) => {
                        // An empty role reports its stable identity with the
                        // crash its last occupant ended in. It does not
                        // subscribe the caller to a future occupant.
                        if last.link_crash().is_some() {
                            send_exit_notification(
                                current.id,
                                crate::monitor::HewNotificationTarget::role(token),
                                last.code,
                                crate::monitor::DownReason::from(last.end) as u32,
                                last.crash_kind.cast_signed(),
                            );
                        }
                        return (0, None);
                    }
                };
                let target_id = target.actor_id();
                let linked = crate::lifetime::live_actors::with_live_incarnation(target, |pin| {
                    if current.id == target_id {
                        return (0, None);
                    }
                    (0, link_current_to(current, pin.actor()))
                });
                if let Some(linked) = linked {
                    return linked;
                }
            }
            (-crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED, None)
        }
    }
}

/// Link the running `current` actor to a pinned `target`: install the link
/// while the target runs, or report the crash it already ended in. Returns the
/// target id when this call installed the link.
fn link_current_to(current: &HewActor, target: &HewActor) -> Option<u64> {
    let (_, end, inserted) = register_link(current, target);
    if let LinkedEnd::Crashed(reason) = end {
        send_exit_signal(current.id, target.id, reason);
    }
    inserted.then_some(target.id)
}

/// Remove the current actor's local subscription; repeated removal is harmless.
#[no_mangle]
pub extern "C" fn hew_native_actor_unlink(target: HewLocalPidId) {
    let current = crate::actor::hew_actor_self();
    if current.is_null() {
        return;
    }
    // SAFETY: the current activation owns its actor allocation.
    let current = unsafe { (*current).id };
    if crate::platform::host_io::unlink_imported_actor(current, target) {
        return;
    }
    match crate::lifetime::local_handles::resolve_current_observed_target(target) {
        Some(crate::lifetime::local_handles::ObservedActorTarget::Actor(target)) => {
            unlink_by_ids(current, target.actor_id());
        }
        Some(crate::lifetime::local_handles::ObservedActorTarget::Role {
            incarnation: Some(target),
            ..
        }) => {
            let _ = crate::lifetime::live_actors::with_live_incarnation(target, |_| {
                unlink_by_ids(current, target.actor_id());
            });
        }
        Some(crate::lifetime::local_handles::ObservedActorTarget::Role {
            incarnation: None,
            ..
        })
        | None => {}
    }
}

/// Remove a bidirectional link between two actors.
///
/// # Safety
///
/// Both `a` and `b` must be valid pointers to [`HewActor`] structs.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_unlink(a: *mut HewActor, b: *mut HewActor) {
    if a.is_null() || b.is_null() {
        return;
    }

    // SAFETY: Caller guarantees `a` is a valid pointer.
    let actor_a = unsafe { &*a };
    // SAFETY: Caller guarantees `b` is a valid pointer.
    let actor_b = unsafe { &*b };

    let id_a = actor_a.id;
    let id_b = actor_b.id;

    unlink_by_ids(id_a, id_b);
}

/// Remove both directions under the same shard ordering as registration.
/// A concurrent link cannot publish between the two removals.
pub(crate) fn unlink_by_ids(a: u64, b: u64) {
    let (first, second) = if get_shard_index(a) <= get_shard_index(b) {
        (a, b)
    } else {
        (b, a)
    };
    let first_shard = get_shard_index(first);
    let second_shard = get_shard_index(second);
    LINK_TABLE[first_shard].access(|left| {
        if first_shard == second_shard {
            remove_link_locked(left, first, second);
            remove_link_locked(left, second, first);
        } else {
            LINK_TABLE[second_shard].access(|right| {
                remove_link_locked(left, first, second);
                remove_link_locked(right, second, first);
            });
        }
    });
}

/// Create a bidirectional link between two stable local actor identities.
#[no_mangle]
pub extern "C" fn hew_local_pid_link(a: HewLocalPidId, b: HewLocalPidId) {
    let (Some(a), Some(b)) = (resolve_current_actor(a), resolve_current_actor(b)) else {
        return;
    };
    if a == b {
        return;
    }
    let (Some(pin_a), Some(pin_b)) = (pin_incarnation(a), pin_incarnation(b)) else {
        return;
    };
    #[cfg(test)]
    run_local_pid_link_registration_hook();
    // SAFETY: both actor allocations stay pinned for the complete operation.
    unsafe { hew_actor_link(pin_a.as_ptr(), pin_b.as_ptr()) };
}

#[cfg(test)]
type LocalPidLinkRegistrationHook = Option<(Arc<Barrier>, Arc<Barrier>)>;

#[cfg(test)]
static LOCAL_PID_LINK_REGISTRATION_HOOK: LazyLock<Mutex<LocalPidLinkRegistrationHook>> =
    LazyLock::new(|| Mutex::new(None));

#[cfg(test)]
fn run_local_pid_link_registration_hook() {
    let hook = LOCAL_PID_LINK_REGISTRATION_HOOK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .clone();
    if let Some((entered, release)) = hook {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
struct LocalPidLinkRegistrationHookGuard;

#[cfg(test)]
impl LocalPidLinkRegistrationHookGuard {
    fn install(entered: Arc<Barrier>, release: Arc<Barrier>) -> Self {
        *LOCAL_PID_LINK_REGISTRATION_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some((entered, release));
        Self
    }
}

#[cfg(test)]
impl Drop for LocalPidLinkRegistrationHookGuard {
    fn drop(&mut self) {
        *LOCAL_PID_LINK_REGISTRATION_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
    }
}

/// Remove a bidirectional link between two stable local actor identities.
#[no_mangle]
pub extern "C" fn hew_local_pid_unlink(a: HewLocalPidId, b: HewLocalPidId) {
    let (Some(a), Some(b)) = (resolve_current_actor(a), resolve_current_actor(b)) else {
        return;
    };
    if a == b {
        return;
    }
    let (Some(pin_a), Some(pin_b)) = (pin_incarnation(a), pin_incarnation(b)) else {
        return;
    };
    // SAFETY: both actor allocations stay pinned for the complete operation.
    unsafe { hew_actor_unlink(pin_a.as_ptr(), pin_b.as_ptr()) };
}

fn add_link_locked(shard: &mut LinkShard, from_id: u64, to_actor_id: u64) -> bool {
    let links = shard.links.entry(from_id).or_default();
    if links
        .iter()
        .any(|entry| entry.linked_actor_id == to_actor_id)
    {
        return false;
    }
    links.push(LinkedActorEntry {
        linked_actor_id: to_actor_id,
    });
    true
}

/// Read a pinned actor's end. The crash code is published before the
/// terminal state, so a crashed state always carries its code. A stopped
/// actor's end is the one its terminal cleanup publishes, which is a crash
/// when cleanup faulted: until then it is still ending, and the link is
/// installed for that publication to answer, under this shard lock.
fn linked_end(actor: &HewActor) -> LinkedEnd {
    let actor_state = actor.actor_state.load(std::sync::atomic::Ordering::Acquire);
    if actor_state == HewActorState::Crashed as i32 {
        return LinkedEnd::Crashed(actor.error_code.load(std::sync::atomic::Ordering::Acquire));
    }
    if actor_state != HewActorState::Stopped as i32 {
        return LinkedEnd::Running;
    }
    match actor.native_completion() {
        None => LinkedEnd::Clean,
        Some(completion) => match completion.end() {
            None => LinkedEnd::Running,
            Some(end) => end
                .link_crash()
                .map_or(LinkedEnd::Clean, LinkedEnd::Crashed),
        },
    }
}

fn send_exit_signal(linked_actor_id: u64, crashed_actor_id: u64, reason: i32) {
    send_exit_notification(
        linked_actor_id,
        crate::monitor::HewNotificationTarget::local(crashed_actor_id),
        reason,
        crate::monitor::DownReason::Crashed as u32,
        crate::internal::types::CrashKind::tag_from_error_code(reason),
    );
}

fn send_exit_notification(
    linked_actor_id: u64,
    target: crate::monitor::HewNotificationTarget,
    reason: i32,
    end_reason: u32,
    crash_kind: i32,
) {
    let Some(linked_actor_pin) = pin_actor_by_id(linked_actor_id) else {
        return;
    };
    let linked_actor = linked_actor_pin.as_ptr();

    {
        let linked_actor_ref = linked_actor_pin.actor();
        if !linked_actor_ref.mailbox.is_null() {
            let exit_data = ExitMessage {
                target,
                reason,
                end_reason,
                crash_kind,
            };

            let data_ptr = (&raw const exit_data).cast::<c_void>();
            let data_size = std::mem::size_of::<ExitMessage>();

            // SAFETY: the ActorId pin keeps the linked actor and mailbox live.
            let sent = unsafe {
                crate::actor::send_system_message(
                    linked_actor,
                    HewSysMsg::Exit,
                    data_ptr.cast_mut(),
                    data_size,
                )
            };
            if sent {
                crate::tracing::record_substrate_event(
                    linked_actor_id,
                    crate::tracing::SPAN_LINK_EXIT,
                    reason,
                );
            }
        }

        #[cfg(test)]
        run_propagate_exit_hook(linked_actor_id);
    }
}

fn remove_link_locked(shard: &mut LinkShard, from_id: u64, to_actor_id: u64) {
    if let Some(linked_actors) = shard.links.get_mut(&from_id) {
        linked_actors.retain(|entry| entry.linked_actor_id != to_actor_id);
        if linked_actors.is_empty() {
            shard.links.remove(&from_id);
        }
    }
}

/// Retire an ended actor's links, sending its crash to every linked actor.
///
/// This function is called from the terminal publication after the actor has
/// transitioned to a terminal state. It removes all links for the actor to
/// prevent infinite propagation loops, then sends EXIT messages when `crash`
/// carries the code it crashed with. A clean end sends nothing.
pub(crate) fn propagate_exit_to_links(actor_id: u64, crash: Option<i32>) {
    let shard_index = get_shard_index(actor_id);

    // Take all linked actors for this actor ID to prevent re-entrancy.
    let linked_actors =
        LINK_TABLE[shard_index].access(|shard| shard.links.remove(&actor_id).unwrap_or_default());

    for linked_actor_entry in linked_actors {
        let linked_id = linked_actor_entry.linked_actor_id;

        // Remove the reverse link: linked_actor -/-> ended actor
        remove_link_by_target(linked_id, actor_id);
        if let Some(reason) = crash {
            send_exit_signal(linked_id, actor_id, reason);
        }
    }
}

/// Wire tag of a cross-node link whose partition crashes the linked actor, the
/// default `link(a)`. It keeps the value older nodes sent for the same
/// behaviour, so a mixed mesh agrees on it.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const LINK_PARTITION_CRASH: u8 = 3;

/// Wire tag of a cross-node link that a partition only removes,
/// `link(a, on_partition: LinkPartition.Unlink)`. Any tag other than
/// [`LINK_PARTITION_CRASH`] reads as this, which is what older nodes meant by
/// every other policy.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const LINK_PARTITION_UNLINK: u8 = 0;

/// Fire a cross-node link-down into a LOCAL linked actor.
///
/// This is the cross-node mirror of [`send_exit_signal`]: when a remote linked
/// peer crashes, the link synthesizes a `HewSysMsg::Exit` into the LOCAL linked
/// actor's MAILBOX and crashes it, exactly as a local link does. Local and
/// cross-node link state stores actor identities only, so delivery resolves
/// and pins the live allocation by id.
///
/// `target` preserves the complete authenticated remote identity. The crash
/// class comes from the decoded notice. `reason` is the actor fault code when
/// available, and `end_reason` carries the terminal or partition classification.
///
/// A link reports only a crash (spec 5.7.1): a peer that stopped or was
/// terminated, and this node's own shutdown, send nothing. A partition ruled
/// certain (`MonitorLost`) crashes the linked actor with `PartitionDetected`
/// unless the link was made with `LinkPartition.Unlink`, which only removes it.
///
/// Returns true if a fatal EXIT was synthesized; false if the end was not
/// fatal to this link or the local actor is already gone.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn deliver_cross_node_link_exit(
    local_actor_id: u64,
    target: crate::node_identity::Location,
    reason: i32,
    end_reason: u32,
    policy_tag: u8,
    crash_kind: i32,
) -> bool {
    let fatal = match crate::monitor::DownReason::try_from(end_reason) {
        Ok(crate::monitor::DownReason::Crashed) => true,
        Ok(crate::monitor::DownReason::MonitorLost) => policy_tag == LINK_PARTITION_CRASH,
        _ => false,
    };
    if !fatal {
        return false;
    }
    // Resolve the live local actor by id; if it is already terminal/freed, there
    // is nothing to crash (idempotent / fail-closed — no fabricated EXIT).
    if crate::lifetime::live_actors::get_actor_ptr_by_id(local_actor_id).is_none() {
        return false;
    }
    // Reuse the proven local EXIT-synthesis path (same HewSysMsg::Exit + CrashKind
    // projection + Idle→Runnable wake), so supervision / exit-trapping behaves
    // identically to a local link EXIT. `send_exit_notification` re-validates and pins
    // liveness before dereferencing the allocation.
    send_exit_notification(
        local_actor_id,
        crate::monitor::HewNotificationTarget::remote(target),
        reason,
        end_reason,
        crash_kind,
    );
    true
}

/// The linked actor whose EXIT delivery pauses, and the barriers it pauses on.
#[cfg(test)]
type PropagateExitHook = Option<(u64, Arc<Barrier>, Arc<Barrier>)>;

#[cfg(test)]
static PROPAGATE_EXIT_HOOK: LazyLock<Mutex<PropagateExitHook>> = LazyLock::new(|| Mutex::new(None));

/// Pause only the delivery the hook names, so an EXIT another test sends
/// meanwhile cannot take the barriers.
#[cfg(test)]
fn run_propagate_exit_hook(linked_actor_id: u64) {
    let hook = {
        let guard = PROPAGATE_EXIT_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        guard.clone()
    };

    if let Some((_, entered, release)) = hook.filter(|(id, _, _)| *id == linked_actor_id) {
        entered.wait();
        release.wait();
    }
}

#[cfg(test)]
struct PropagateExitHookGuard;

#[cfg(test)]
impl PropagateExitHookGuard {
    fn install(linked_actor_id: u64, entered: Arc<Barrier>, release: Arc<Barrier>) -> Self {
        let mut guard = PROPAGATE_EXIT_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *guard = Some((linked_actor_id, entered, release));
        Self
    }
}

#[cfg(test)]
impl Drop for PropagateExitHookGuard {
    fn drop(&mut self) {
        let mut guard = PROPAGATE_EXIT_HOOK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *guard = None;
    }
}

/// Remove all links where the target is the specified actor ID.
/// This is used to clean up reverse links when an actor exits.
fn remove_link_by_target(from_id: u64, target_id: u64) {
    let shard_index = get_shard_index(from_id);
    LINK_TABLE[shard_index].access(|shard| {
        if let Some(linked_actors) = shard.links.get_mut(&from_id) {
            linked_actors.retain(|entry| entry.linked_actor_id != target_id);

            if linked_actors.is_empty() {
                shard.links.remove(&from_id);
            }
        }
    });
}

/// Remove all link entries for a given actor (by ID) and purge its identity
/// from every other actor's link list across all shards.
///
/// Called from `hew_actor_free` before deallocation to remove stale semantic
/// relationships without retaining allocation addresses.
pub(crate) fn remove_all_links_for_actor(actor_id: u64, _actor_addr: *mut HewActor) {
    // Remove the actor's own link-list entry from its shard.
    let own_shard = get_shard_index(actor_id);
    LINK_TABLE[own_shard].access(|shard| {
        shard.links.remove(&actor_id);
    });

    // Scan all shards and remove this actor's identity from other actors'
    // link lists. This is O(shards × entries) but actors rarely have many
    // links, and this only runs at free time.
    for shard_rw in LINK_TABLE.iter() {
        shard_rw.access(|shard| {
            shard.links.retain(|_id, linked_actors| {
                linked_actors.retain(|entry| entry.linked_actor_id != actor_id);
                !linked_actors.is_empty()
            });
        });
    }
}

/// Fixed actor-mailbox payload for `CrashNotification { target, kind }`.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct ExitMessage {
    pub target: crate::monitor::HewNotificationTarget,
    /// Peer fault code when `end_reason == DownReason::Crashed`, or `0` for
    /// a clean/partition end (never a `HewActorState` discriminant).
    pub reason: i32,
    /// [`crate::monitor::DownReason`] discriminant (`Stopped`, `Terminated`,
    /// `Crashed`, `MonitorLost`, `LocalShutdown`).
    pub end_reason: u32,
    pub crash_kind: i32,
}

// ── Test-only crash ledger + probe FFI (cross-node link cascade observability) ────
//
// The cross-node link fixtures need to confirm a LOCAL linked actor actually
// CRASHED (terminal Crashed) after a cross-node link-down — proving the link-down
// landed in the mailbox as a HewSysMsg::Exit and applied link policy, rather than
// being mistaken for a typed monitor DOWN. A crashed actor is freed, so the death
// must be recorded somewhere it survives the free. This ledger does that, gated
// by HEW_LINK_PROBE so production pays nothing (the env is read once into a
// LazyLock).

/// Sentinel returned by `hew_link_probe_terminal_state` when the actor has not
/// (yet) reached a terminal state recorded in the probe ledger.
const LINK_PROBE_NOT_TERMINAL: i64 = -999;

/// Whether the probe ledger is active (`HEW_LINK_PROBE` set). Read once.
#[cfg(not(target_arch = "wasm32"))]
static LINK_PROBE_ENABLED: LazyLock<bool> =
    LazyLock::new(|| std::env::var_os("HEW_LINK_PROBE").is_some());

/// `actor_id -> terminal reason`, populated by `propagate_exit_to_links` when the
/// probe is enabled. Survives the actor's free so a fixture can poll it.
static LINK_PROBE_LEDGER: LazyLock<std::sync::Mutex<HashMap<u64, i32>>> =
    LazyLock::new(|| std::sync::Mutex::new(HashMap::new()));

/// Record an actor's TERMINAL STATE (`HewActorState`: Crashed == 5, Stopped ==
/// 6) in the probe ledger (no-op unless enabled). Called from `hew_actor_trap`
/// with the terminal state — distinct from the link EXIT reason — so a fixture
/// can assert the local linked actor reached `Crashed`, proving the mailbox-EXIT
/// cascade drove a controlled crash (not the exhaustiveness `llvm.trap`).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn record_link_probe_terminal(actor_id: u64, terminal_state: i32) {
    if !*LINK_PROBE_ENABLED {
        return;
    }
    let mut ledger = LINK_PROBE_LEDGER
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ledger.insert(actor_id, terminal_state);
}

/// Test-introspection probe: report the recorded terminal reason for `actor_id`,
/// or [`LINK_PROBE_NOT_TERMINAL`] if it has not reached a terminal state. Used by
/// the two-process link fixtures to assert the LOCAL linked actor crashed
/// (reason == `HewActorState::Crashed` == 5). Not user-callable; the compiler emits
/// no calls to this symbol. Callable from `.hew` via
/// `extern "C" { fn hew_link_probe_terminal_state(actor_id: i64) -> i64; }`.
#[no_mangle]
pub extern "C" fn hew_link_probe_terminal_state(actor_id: i64) -> i64 {
    #[expect(
        clippy::cast_sign_loss,
        reason = "actor_id originates from a u64 actor counter reinterpreted as i64 on the Hew side"
    )]
    let actor_id = actor_id as u64;
    let ledger = LINK_PROBE_LEDGER
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ledger
        .get(&actor_id)
        .map_or(LINK_PROBE_NOT_TERMINAL, |&reason| i64::from(reason))
}

/// Returns true if any link entries reference the given actor identity.
#[cfg(test)]
pub(crate) fn has_links_for_actor(actor_id: u64, _actor_addr: *mut HewActor) -> bool {
    let own_shard = get_shard_index(actor_id);
    if LINK_TABLE[own_shard].read_access(|shard| shard.links.contains_key(&actor_id)) {
        return true;
    }
    // Check if this actor appears as a target in any other actor's link list.
    for shard_rw in LINK_TABLE.iter() {
        let hit = shard_rw.read_access(|shard| {
            shard
                .links
                .values()
                .any(|linked| linked.iter().any(|entry| entry.linked_actor_id == actor_id))
        });
        if hit {
            return true;
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64};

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

    /// A stub actor whose id no spawn issues, so its link-table entries never
    /// meet a real actor's.
    fn create_test_actor(n: u64) -> HewActor {
        HewActor {
            sched_link_next: AtomicPtr::new(std::ptr::null_mut()),
            id: crate::lifetime::live_actors::never_issued_actor_id_for_test(n),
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
            state_drop_borrowed: AtomicBool::new(false),
            parked_ask_channel: AtomicPtr::new(std::ptr::null_mut()),
            checked_invocation: AtomicPtr::new(std::ptr::null_mut()),
            #[cfg(not(target_arch = "wasm32"))]
            pending_external_trap_code: AtomicI32::new(0),
            #[cfg(not(target_arch = "wasm32"))]
            native: None,
            parse_errors: crate::parse_error_slot::ActorParseErrors::new(),
            state_lock: crate::actor::ActorStateLock::new(),
        }
    }

    #[test]
    fn test_link_creation_and_removal() {
        let mut actor_a = create_test_actor(100);
        let mut actor_b = create_test_actor(200);
        let (id_a, id_b) = (actor_a.id, actor_b.id);

        let a_ptr = &raw mut actor_a;
        let b_ptr = &raw mut actor_b;

        // Create bidirectional link
        // SAFETY: a_ptr and b_ptr are valid pointers to stack-allocated test actors.
        unsafe {
            hew_actor_link(a_ptr, b_ptr);
        }

        // Verify links exist
        let shard_a = get_shard_index(id_a);
        let shard_b = get_shard_index(id_b);

        LINK_TABLE[shard_a].read_access(|table_a| {
            assert!(table_a
                .links
                .get(&id_a)
                .is_some_and(|v| v.contains(&LinkedActorEntry {
                    linked_actor_id: id_b,
                })));
        });
        LINK_TABLE[shard_b].read_access(|table_b| {
            assert!(table_b
                .links
                .get(&id_b)
                .is_some_and(|v| v.contains(&LinkedActorEntry {
                    linked_actor_id: id_a,
                })));
        });

        // Remove link
        // SAFETY: a_ptr and b_ptr are valid pointers to stack-allocated test actors.
        unsafe {
            hew_actor_unlink(a_ptr, b_ptr);
        }

        // Verify links are removed
        LINK_TABLE[shard_a].read_access(|table_a| {
            assert!(!table_a
                .links
                .get(&id_a)
                .is_some_and(|v| v.iter().any(|entry| entry.linked_actor_id == id_b)));
        });
        LINK_TABLE[shard_b].read_access(|table_b| {
            assert!(!table_b
                .links
                .get(&id_b)
                .is_some_and(|v| v.iter().any(|entry| entry.linked_actor_id == id_a)));
        });
    }

    #[test]
    fn local_pid_link_persists_actor_ids_and_unlinks_by_identity() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: empty state and the no-op dispatch form valid actor spawns.
        let actor_a =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: same contract as actor_a.
        let actor_b =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        assert!(!actor_a.is_null() && !actor_b.is_null());
        // SAFETY: both actors remain live through unlink and free.
        let (id_a, token_a, id_b, token_b) = unsafe {
            (
                (*actor_a).id,
                (*actor_a).local_pid_id,
                (*actor_b).id,
                (*actor_b).local_pid_id,
            )
        };

        hew_local_pid_link(token_a, token_a);
        assert!(!has_links_for_actor(id_a, actor_a));
        hew_local_pid_link(token_a, token_b);
        assert!(has_links_for_actor(id_a, actor_a));
        assert!(has_links_for_actor(id_b, actor_b));
        let shard_a = get_shard_index(id_a);
        LINK_TABLE[shard_a].read_access(|shard| {
            assert!(shard.links.get(&id_a).is_some_and(|entries| {
                entries
                    == &[LinkedActorEntry {
                        linked_actor_id: id_b,
                    }]
            }));
        });

        hew_local_pid_unlink(token_a, token_b);
        assert!(!has_links_for_actor(id_a, actor_a));
        assert!(!has_links_for_actor(id_b, actor_b));

        // SAFETY: both actors are idle and no longer linked.
        unsafe {
            assert_eq!(crate::actor::hew_actor_free(actor_a), 0);
            assert_eq!(crate::actor::hew_actor_free(actor_b), 0);
        }
    }

    #[test]
    fn free_drains_pinned_local_link_before_final_registry_scrub() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: empty state and the no-op dispatch form valid actor spawns.
        let actor_a =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        // SAFETY: same contract as actor_a.
        let actor_b =
            unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) };
        assert!(!actor_a.is_null() && !actor_b.is_null());
        // SAFETY: both fresh actors are live.
        let (id_a, token_a, id_b, token_b) = unsafe {
            (
                (*actor_a).id,
                (*actor_a).local_pid_id,
                (*actor_b).id,
                (*actor_b).local_pid_id,
            )
        };

        let registration_entered = Arc::new(Barrier::new(2));
        let registration_release = Arc::new(Barrier::new(2));
        let _registration_hook = LocalPidLinkRegistrationHookGuard::install(
            registration_entered.clone(),
            registration_release.clone(),
        );
        let free_entered = Arc::new(Barrier::new(2));
        let free_release = Arc::new(Barrier::new(2));
        let _free_hook = crate::actor::install_free_pre_latch_registration_hook_for_test(
            id_b,
            free_entered.clone(),
            free_release.clone(),
        );
        let registration = std::thread::spawn(move || hew_local_pid_link(token_a, token_b));
        registration_entered.wait();

        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let actor_b_addr = actor_b as usize;
        let free = std::thread::spawn(move || {
            // SAFETY: actor_b remains allocated until its pins drain.
            let rc = unsafe { crate::actor::hew_actor_free(actor_b_addr as *mut HewActor) };
            done_tx.send(rc).expect("free completion receiver");
        });
        free_entered.wait();
        assert!(
            matches!(
                done_rx.try_recv(),
                Err(std::sync::mpsc::TryRecvError::Empty)
            ),
            "free must not complete before the pinned registration"
        );

        registration_release.wait();
        registration.join().expect("link registration thread");
        assert!(has_links_for_actor(id_a, actor_a));
        assert!(has_links_for_actor(id_b, actor_b));

        free_release.wait();
        free.join().expect("free thread");
        assert_eq!(done_rx.recv().expect("free result"), 0);

        assert!(!has_links_for_actor(id_a, std::ptr::null_mut()));
        assert!(!has_links_for_actor(id_b, std::ptr::null_mut()));

        // SAFETY: actor_a remains idle, live, and unlinked.
        assert_eq!(unsafe { crate::actor::hew_actor_free(actor_a) }, 0);
    }

    #[test]
    fn test_null_actor_handling() {
        let mut actor = create_test_actor(300);
        let actor_ptr = &raw mut actor;

        // These should not panic
        // SAFETY: Testing null pointer handling; functions handle null gracefully.
        unsafe {
            hew_actor_link(std::ptr::null_mut(), actor_ptr);
            hew_actor_link(actor_ptr, std::ptr::null_mut());
            hew_actor_link(std::ptr::null_mut(), std::ptr::null_mut());

            hew_actor_unlink(std::ptr::null_mut(), actor_ptr);
            hew_actor_unlink(actor_ptr, std::ptr::null_mut());
            hew_actor_unlink(std::ptr::null_mut(), std::ptr::null_mut());
        }

        // Self-linking should be ignored
        // SAFETY: actor_ptr is a valid pointer; self-link is a no-op.
        unsafe {
            hew_actor_link(actor_ptr, actor_ptr);
        }

        let shard = get_shard_index(actor.id);
        LINK_TABLE[shard].read_access(|table| assert!(!table.links.contains_key(&actor.id)));
    }

    /// Link operations survive a poisoned `RwLock` shard.
    #[test]
    fn link_survives_poisoned_shard() {
        // Poison a standalone RwLock to prove the pattern works.
        let lock = std::sync::RwLock::new(42);
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _guard = lock.write().unwrap();
            panic!("intentional poison");
        }));
        assert!(lock.is_poisoned());

        // The global LINK_TABLE wraps each shard in PoisonSafeRw, so
        // link/unlink must not panic even if another thread poisoned a shard.
        let mut actor_a = create_test_actor(900);
        let mut actor_b = create_test_actor(901);

        let a_ptr = &raw mut actor_a;
        let b_ptr = &raw mut actor_b;

        // SAFETY: a_ptr and b_ptr are valid pointers to stack-allocated test actors.
        unsafe {
            hew_actor_link(a_ptr, b_ptr);
            hew_actor_unlink(a_ptr, b_ptr);
        }
    }

    #[test]
    fn remove_all_links_clears_both_directions() {
        let mut actor_a = create_test_actor(30_100);
        let mut actor_b = create_test_actor(30_200);
        let (id_a, id_b) = (actor_a.id, actor_b.id);
        let a_ptr = &raw mut actor_a;
        let b_ptr = &raw mut actor_b;

        // SAFETY: Both are valid stack-allocated test actors.
        unsafe { hew_actor_link(a_ptr, b_ptr) };

        // Precondition: both directions exist.
        assert!(has_links_for_actor(id_a, a_ptr));
        assert!(has_links_for_actor(id_b, b_ptr));

        // Act: remove all links for actor A (simulating hew_actor_free).
        remove_all_links_for_actor(id_a, a_ptr);

        // Actor A's own entry and its address in B's list should both be gone.
        assert!(
            !has_links_for_actor(id_a, a_ptr),
            "actor A should have no link entries after cleanup"
        );

        // Actor B's own entry that pointed to A should also be gone.
        let shard_b = get_shard_index(id_b);
        LINK_TABLE[shard_b].read_access(|table_b| {
            let b_links = table_b.links.get(&id_b);
            assert!(
                b_links.is_none()
                    || !b_links
                        .unwrap()
                        .iter()
                        .any(|entry| entry.linked_actor_id == id_a),
                "actor B's link list should no longer reference actor A"
            );
        });
    }

    #[test]
    fn remove_all_links_no_links_does_not_panic() {
        // An actor with no links — cleanup should be a no-op.
        let actor = create_test_actor(30_300);
        let ptr = (&raw const actor).cast_mut();
        remove_all_links_for_actor(actor.id, ptr);
        assert!(!has_links_for_actor(actor.id, ptr));
    }

    #[test]
    fn late_link_to_terminal_actor_installs_no_entries() {
        let mut survivor = create_test_actor(30_400);
        let mut terminal = create_test_actor(30_401);
        let (survivor_id, terminal_id) = (survivor.id, terminal.id);
        let survivor_ptr = &raw mut survivor;
        let terminal_ptr = &raw mut terminal;

        for state in [HewActorState::Crashed, HewActorState::Stopped] {
            terminal
                .actor_state
                .store(state as i32, std::sync::atomic::Ordering::Release);
            // SAFETY: Both are valid stack-allocated test actors.
            unsafe { hew_actor_link(survivor_ptr, terminal_ptr) };

            assert!(
                !has_links_for_actor(survivor_id, survivor_ptr),
                "late link should not create survivor-side stale entries"
            );
            assert!(
                !has_links_for_actor(terminal_id, terminal_ptr),
                "late link should not recreate terminal-side stale entries"
            );
        }
    }

    /// Take the one system message `actor` holds, if any, as an EXIT payload.
    ///
    /// # Safety
    /// `actor` is a live spawned actor with no concurrent consumer.
    unsafe fn take_exit(actor: *mut HewActor) -> Option<ExitMessage> {
        // SAFETY: the caller owns the mailbox consumer.
        let mailbox = unsafe { (*actor).mailbox }.cast::<mailbox::HewMailbox>();
        // SAFETY: as above.
        let node = unsafe { mailbox::hew_mailbox_try_recv_sys(mailbox) };
        if node.is_null() {
            return None;
        }
        // SAFETY: a dequeued node owns its payload until it is freed.
        let exit = unsafe {
            assert_eq!((*node).msg_type, HewSysMsg::Exit.as_i32());
            *((*node).data.cast::<ExitMessage>())
        };
        // SAFETY: the node was dequeued above and is freed once.
        unsafe { mailbox::hew_msg_node_free(node) };
        Some(exit)
    }

    #[test]
    fn links_report_a_crash_in_either_order_and_a_clean_end_in_neither() {
        let _guard = crate::runtime_test_guard();
        // SAFETY: spawned actors are owned by this test, never scheduled, and
        // freed before return.
        unsafe {
            let spawn = || {
                let actor =
                    crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
                assert!(!actor.is_null());
                actor
            };
            let (linker, crashed, stopped) = (spawn(), spawn(), spawn());
            // A runnable linker takes each EXIT without a wake.
            (*linker).actor_state.store(
                HewActorState::Runnable as i32,
                std::sync::atomic::Ordering::Release,
            );
            (*crashed)
                .error_code
                .store(77, std::sync::atomic::Ordering::Release);
            (*crashed).actor_state.store(
                HewActorState::Crashed as i32,
                std::sync::atomic::Ordering::Release,
            );
            (*stopped).actor_state.store(
                HewActorState::Stopped as i32,
                std::sync::atomic::Ordering::Release,
            );

            // Linked after the end: the crash arrives at once, the clean end
            // never does.
            hew_actor_link(linker, crashed);
            let exit = take_exit(linker).expect("a late link to a crash reports it");
            assert_eq!(
                exit.target,
                crate::monitor::HewNotificationTarget::local((*crashed).id)
            );
            assert_eq!(exit.reason, 77);
            assert_eq!(exit.end_reason, crate::monitor::DownReason::Crashed as u32);
            assert_eq!(
                exit.crash_kind,
                crate::internal::types::CrashKind::tag_from_error_code(77)
            );
            hew_actor_link(linker, stopped);
            assert!(take_exit(linker).is_none(), "a clean end is not reported");

            // Linked before the end: the same two answers.
            let (running, other) = (spawn(), spawn());
            hew_actor_link(linker, running);
            hew_actor_link(linker, other);
            propagate_exit_to_links((*running).id, None);
            assert!(take_exit(linker).is_none(), "a clean end is not reported");
            assert!(!has_links_for_actor((*running).id, running));
            propagate_exit_to_links((*other).id, Some(77));
            assert_eq!(take_exit(linker).map(|exit| exit.reason), Some(77));
            assert!(!has_links_for_actor((*linker).id, linker));

            (*linker).actor_state.store(
                HewActorState::Idle as i32,
                std::sync::atomic::Ordering::Release,
            );
            for actor in [linker, crashed, stopped, running, other] {
                assert_eq!(crate::actor::hew_actor_free(actor), 0);
            }
        }
    }

    #[test]
    fn propagate_exit_keeps_actor_live_through_sys_send() {
        let _guard = crate::runtime_test_guard();
        let entered = Arc::new(Barrier::new(2));
        let release = Arc::new(Barrier::new(2));

        // SAFETY: spawned actors are owned by this test and freed before return.
        unsafe {
            let linked_actor =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            let target =
                crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch));
            assert!(!linked_actor.is_null());
            assert!(!target.is_null());

            (*linked_actor).actor_state.store(
                HewActorState::Runnable as i32,
                std::sync::atomic::Ordering::Release,
            );

            hew_actor_link(linked_actor, target);
            let target_id = (*target).id;
            let _hook = PropagateExitHookGuard::install(
                (*linked_actor).id,
                Arc::clone(&entered),
                Arc::clone(&release),
            );

            let propagate =
                std::thread::spawn(move || propagate_exit_to_links(target_id, Some(91)));
            entered.wait();

            // The EXIT message has now been delivered: `propagate` is parked
            // in the hook still holding the linked actor's liveness pin, so
            // `hew_mailbox_send_sys` already completed. Verify delivery
            // from the main thread *before* spawning the free thread. The
            // thread spawn below is a happens-before edge, so this read +
            // node free is ordered ahead of the free thread's later mailbox
            // teardown and the two never race. (Reading the mailbox
            // concurrently with a pending free instead would race its drain,
            // ordered only by the std `Barrier` the runtime cannot expose to
            // ThreadSanitizer.)
            let mailbox = (*linked_actor).mailbox.cast::<mailbox::HewMailbox>();
            let node = mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert!(!node.is_null());
            assert_eq!((*node).msg_type, HewSysMsg::Exit.as_i32());
            let payload = &*((*node).data.cast::<ExitMessage>());
            assert_eq!(
                payload.target,
                crate::monitor::HewNotificationTarget::local(target_id)
            );
            assert_eq!(payload.reason, 91);
            assert_eq!(
                payload.end_reason,
                crate::monitor::DownReason::Crashed as u32
            );
            // M-7 substrate: the delivered EXIT message carries the projected
            // CrashKind tag. reason 91 is not a known trap code → Signal(91) →
            // CrashKind::Crashed (tag 0). Exact-value (wire-contract-presence).
            assert_eq!(
                payload.crash_kind,
                crate::internal::types::CrashKind::Crashed.tag(),
                "EXIT message must carry the projected CrashKind tag (Crashed for a generic signal)"
            );
            mailbox::hew_msg_node_free(node);

            (*linked_actor).actor_state.store(
                HewActorState::Idle as i32,
                std::sync::atomic::Ordering::Release,
            );

            // Free pauses after retiring the actor, immediately before it
            // drains the pin `propagate` still holds.
            let free_entered = Arc::new(Barrier::new(2));
            let free_release = Arc::new(Barrier::new(2));
            let _free_hook = crate::actor::install_free_post_retire_registration_hook_for_test(
                (*linked_actor).id,
                Arc::clone(&free_entered),
                Arc::clone(&free_release),
            );
            let free_done = Arc::new(AtomicBool::new(false));
            let linked_actor_addr = linked_actor as usize;
            let free_done_thread = Arc::clone(&free_done);
            let free_handle = std::thread::spawn(move || {
                let rc = crate::actor::hew_actor_free(linked_actor_addr as *mut HewActor);
                assert_eq!(rc, 0);
                free_done_thread.store(true, std::sync::atomic::Ordering::Release);
            });

            free_entered.wait();
            free_release.wait();
            assert!(
                !free_done.load(std::sync::atomic::Ordering::Acquire),
                "hew_actor_free must wait until propagate_exit_to_links releases its actor pin"
            );

            release.wait();
            propagate.join().unwrap();
            free_handle.join().unwrap();

            assert_eq!(crate::actor::hew_actor_free(target), 0);
        }
    }
}
