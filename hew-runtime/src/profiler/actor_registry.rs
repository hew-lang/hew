//! Global actor registry for profiler enumeration.
//!
//! Tracks all live actors so the profiler dashboard can list them with
//! their per-actor statistics (message count, processing time).
//!
//! Registration is O(1) and lock-free for the common path (spawn/free).
//! Enumeration (used by the HTTP API) takes a brief lock.
//!
//! Snapshots name each actor's type through [`crate::actor_names`].

use crate::lifetime::PoisonSafe;
use crate::send_ptr::SendPtr;
use std::collections::HashMap;
use std::sync::atomic::Ordering;

use crate::actor::HewActor;
use crate::internal::types::HewActorState;
use crate::mailbox::HewMailbox;

/// Global registry of live actors. Keyed by actor ID.
static REGISTRY: PoisonSafe<Option<HashMap<u64, SendPtr<HewActor>>>> = PoisonSafe::new(None);

/// Look up the dispatch function pointer (as `usize`) for a live actor by its ID.
///
/// Returns `Some(dispatch_fn_as_usize)` when the actor is currently registered in
/// the profiler registry, or `None` if the actor has already been freed or was
/// never registered.
///
/// `HewTraceEvent` is frozen by the `hew_trace_drain` C ABI
/// (`scripts/cabi-surface.json`) and cannot carry a dispatch pointer. Internal
/// `TraceEventRecord` snapshots capture the dispatch pointer at emission time
/// where available; this live-registry lookup provides the fallback when
/// resolving `(dispatch_fn, msg_type)` handler names during JSON export.
#[must_use]
pub fn lookup_dispatch_for_actor_id(actor_id: u64) -> Option<usize> {
    capture_actor_identity(actor_id).and_then(|(_, dispatch)| (dispatch != 0).then_some(dispatch))
}

pub(crate) fn actor_identity(actor: &HewActor) -> hew_observe_protocol::ActorIdentity {
    hew_observe_protocol::ActorIdentity {
        actor_id: actor.id,
        spawn_serial: Some(actor.spawn_serial()),
        actor_type: crate::actor_names::registered_type(
            actor.dispatch.map_or(0, |dispatch| dispatch as usize),
        ),
    }
}

pub(crate) fn capture_actor_identity(
    actor_id: u64,
) -> Option<(hew_observe_protocol::ActorIdentity, usize)> {
    REGISTRY.access(|guard| {
        let map = guard.as_ref()?;
        let ptr = map.get(&actor_id)?.as_ptr();
        // SAFETY: unregister precedes destruction and takes this same registry lock.
        let actor = unsafe { &*ptr };
        Some((
            actor_identity(actor),
            actor.dispatch.map_or(0, |dispatch| dispatch as usize),
        ))
    })
}

/// Register a newly spawned actor.
///
/// # Safety
///
/// `actor` must point to a valid, live `HewActor`.
pub unsafe fn register(actor: *mut HewActor) {
    if actor.is_null() {
        return;
    }
    // SAFETY: Actor was just allocated and is valid.
    let id = unsafe { (*actor).id };
    REGISTRY.access(|guard| {
        // SAFETY: `HewActor` is `Send + Sync` (see actor.rs).  The registry only
        // holds pointers to live actors and `unregister` removes the entry
        // before the actor is freed, so the pointer is valid for the duration
        // of its registration.
        let entry = unsafe { SendPtr::new(actor) };
        guard.get_or_insert_with(HashMap::new).insert(id, entry);
    });
}

/// Unregister an actor about to be freed.
///
/// # Safety
///
/// `actor` must point to a valid, live `HewActor`.
pub unsafe fn unregister(actor: *mut HewActor) {
    if actor.is_null() {
        return;
    }
    // SAFETY: Actor is still valid at this point (called before free).
    let id = unsafe { (*actor).id };
    REGISTRY.access(|guard| {
        if let Some(map) = guard.as_mut() {
            map.remove(&id);
        }
    });
}

/// Snapshot of a single actor's stats for the profiler API.
#[derive(Debug, Clone)]
pub struct ActorSnapshot {
    /// Actor ID.
    pub id: u64,
    /// Hew actor type name, e.g. `"Counter"`.  Defaults to `"Actor"` when the
    /// type has not been registered via `hew_actor_register_type`.
    ///
    /// The owned name remains valid after registry reset.
    pub actor_type: String,
    /// Current lifecycle state.
    pub state: &'static str,
    /// Total messages dispatched.
    pub messages_processed: u64,
    /// Cumulative processing time in nanoseconds.
    pub processing_time_ns: u64,
    /// Current mailbox queue depth.
    pub mailbox_depth: i64,
    /// Mailbox high-water mark.
    pub mailbox_hwm: i64,
    pub identity: Option<hew_observe_protocol::ActorIdentity>,
    pub mailbox: Option<hew_observe_protocol::MailboxStats>,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct MailboxAggregate {
    pub sum_depth: u64,
    pub max_depth: u64,
    pub p99_depth: u64,
}

/// Enumerate all live actors and return a snapshot of their stats.
pub fn snapshot_all() -> Vec<ActorSnapshot> {
    REGISTRY.access(|guard| {
        let Some(map) = guard.as_ref() else {
            return Vec::new();
        };

        let mut result = Vec::with_capacity(map.len());
        for entry in map.values() {
            let actor_ptr = entry.as_ptr();
            // SAFETY: Actor is registered and not yet freed. The pointer
            // is valid and the atomic fields can be read concurrently.
            let a = unsafe { &*actor_ptr };

            let state_int = a.actor_state.load(Ordering::Relaxed);
            let state_name = if state_int == HewActorState::Idle as i32 {
                "idle"
            } else if state_int == HewActorState::Runnable as i32 {
                "runnable"
            } else if state_int == HewActorState::Running as i32 {
                "running"
            } else if state_int == HewActorState::Suspended as i32 {
                "suspended"
            } else if state_int == HewActorState::Stopping as i32 {
                "stopping"
            } else if state_int == HewActorState::Crashing as i32 {
                "crashing"
            } else if state_int == HewActorState::Crashed as i32 {
                "crashed"
            } else if state_int == HewActorState::Stopped as i32 {
                "stopped"
            } else {
                "unknown"
            };

            let (depth, hwm) = if a.mailbox.is_null() {
                (0, 0)
            } else {
                let mb = a.mailbox.cast::<HewMailbox>();
                // SAFETY: Mailbox is valid while actor is registered.
                let mb_ref = unsafe { &*mb };
                (
                    mb_ref.count.load(Ordering::Relaxed),
                    mb_ref.high_water_mark.load(Ordering::Relaxed),
                )
            };

            let actor_type = crate::actor_names::type_name_of(a.dispatch);

            result.push(ActorSnapshot {
                id: a.id,
                actor_type,
                state: state_name,
                messages_processed: a.prof_messages_processed.load(Ordering::Relaxed),
                processing_time_ns: a.prof_processing_time_ns.load(Ordering::Relaxed),
                mailbox_depth: depth,
                mailbox_hwm: hwm,
                identity: Some(actor_identity(a)),
                // SAFETY: the registered actor retains its mailbox under this registry lock.
                mailbox: unsafe { a.mailbox.cast::<HewMailbox>().as_ref() }.map(HewMailbox::stats),
            });
        }

        // Sort by ID for stable ordering.
        result.sort_by_key(|s| s.id);
        result
    })
}

/// Count live actors currently in a specific scheduler state.
#[must_use]
pub fn state_count(state: i32) -> u64 {
    REGISTRY.access(|guard| {
        guard.as_ref().map_or(0, |map| {
            map.values()
                .filter(|entry| {
                    let actor_ptr = entry.as_ptr();
                    // SAFETY: Actor is registered and not yet freed.
                    unsafe { (*actor_ptr).actor_state.load(Ordering::Relaxed) == state }
                })
                .count() as u64
        })
    })
}

/// Count runnable actors that have a parked continuation ready to resume.
#[must_use]
pub fn runnable_coroutine_count() -> u64 {
    REGISTRY.access(|guard| {
        guard.as_ref().map_or(0, |map| {
            map.values()
                .filter(|entry| {
                    let actor_ptr = entry.as_ptr();
                    // SAFETY: Actor is registered and not yet freed.
                    unsafe {
                        (*actor_ptr).actor_state.load(Ordering::Relaxed)
                            == HewActorState::Runnable as i32
                            && !(*actor_ptr)
                                .suspended_cont
                                .load(Ordering::Relaxed)
                                .is_null()
                    }
                })
                .count() as u64
        })
    })
}

#[must_use]
pub fn mailbox_aggregate() -> MailboxAggregate {
    REGISTRY.access(|guard| {
        let Some(map) = guard.as_ref() else {
            return MailboxAggregate::default();
        };
        let mut depths = Vec::with_capacity(map.len());
        for entry in map.values() {
            let actor_ptr = entry.as_ptr();
            // SAFETY: Actor is registered and not yet freed.
            let actor = unsafe { &*actor_ptr };
            if actor.mailbox.is_null() {
                depths.push(0_u64);
                continue;
            }
            let mailbox = actor.mailbox.cast::<HewMailbox>();
            // SAFETY: Mailbox is valid while actor is registered.
            let depth = unsafe { (*mailbox).count.load(Ordering::Relaxed) }
                .max(0)
                .cast_unsigned();
            depths.push(depth);
        }
        if depths.is_empty() {
            return MailboxAggregate::default();
        }
        depths.sort_unstable();
        let sum_depth = depths.iter().copied().sum();
        let max_depth = *depths.last().unwrap_or(&0);
        let p99_index = ((depths.len() * 99).saturating_add(99) / 100).saturating_sub(1);
        MailboxAggregate {
            sum_depth,
            max_depth,
            p99_depth: depths[p99_index.min(depths.len() - 1)],
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::actor_names::register_dispatch_type;
    use std::sync::Mutex;

    /// Serialise tests that modify shared registry state.
    // INTENTIONAL: TEST_LOCK uses raw Mutex; short-lived test serialisation
    // barrier, closure API adds no value here.
    static TEST_LOCK: Mutex<()> = Mutex::new(());

    unsafe extern "C-unwind" fn fake_dispatch_reclaim(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _s: *mut std::ffi::c_void,
        _m: i32,
        _p: *mut std::ffi::c_void,
        _n: usize,
        _borrow_mode: i32,
    ) -> *mut std::ffi::c_void {
        std::ptr::null_mut()
    }

    /// Profiler snapshots remain valid when scheduler shutdown clears the registry.
    #[test]
    fn snapshot_actor_type_survives_registry_clear() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let _names = crate::actor_names::lock_for_test();

        crate::actor_names::clear();
        REGISTRY.access(|reg| {
            if let Some(m) = reg.as_mut() {
                m.clear();
            }
        });

        register_dispatch_type(Some(fake_dispatch_reclaim), "RetainedActor".to_owned());

        // `mailbox` is null so snapshot_all skips the mailbox read. We
        // unregister before the Box drops so the registry never holds a
        // dangling pointer.
        let mut actor = Box::new(crate::test_actor::stub_actor());
        actor.id = 0x0bad_f00d_dead_0001;
        actor.dispatch = Some(fake_dispatch_reclaim);
        let actor_ptr: *mut HewActor = &raw mut *actor;
        // SAFETY: actor_ptr is valid for the duration of this test.
        unsafe { register(actor_ptr) };

        // Take the snapshot the profiler server thread would hold across teardown.
        let snapshots = snapshot_all();
        let snap = snapshots
            .iter()
            .find(|s| s.id == actor.id)
            .cloned()
            .expect("registered actor must appear in snapshot");
        assert_eq!(
            snap.actor_type, "RetainedActor",
            "snapshot must carry the registered type name before clear"
        );

        // Now reclaim the leaked backing allocation — the exact byte the field
        // would have pointed at were it still a borrow.
        crate::actor_names::clear();

        // Reading the retained snapshot after the clear must not touch freed
        // memory; the owned copy still holds the name.
        assert_eq!(
            snap.actor_type, "RetainedActor",
            "snapshot actor_type must survive clear_dispatch_registry (owned, not borrowed)"
        );

        // SAFETY: actor_ptr is still valid; actor has not been freed.
        unsafe { unregister(actor_ptr) };
    }

    unsafe extern "C-unwind" fn fake_dispatch_e(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _s: *mut std::ffi::c_void,
        _m: i32,
        _p: *mut std::ffi::c_void,
        _n: usize,
        _borrow_mode: i32,
    ) -> *mut std::ffi::c_void {
        std::ptr::null_mut()
    }

    /// Regression test for the `hew_sched_shutdown` ordering bug:
    ///
    /// `session_reset()` (which calls `crate::actor_names::clear()`) must fire
    /// AFTER the exit profile snapshot runs, not before.  If the reset fires
    /// first, `snapshot_all()` sees an empty dispatch-type registry and falls
    /// back to "Actor" for every actor — degrading exit profile labels.
    ///
    /// This test proves the invariant at the snapshot seam: `snapshot_all`
    /// returns the registered type name before clear and "Actor" after,
    /// confirming that calling clear before snapshot loses the type label.
    #[test]
    fn snapshot_preserves_type_name_before_session_reset() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let _names = crate::actor_names::lock_for_test();

        // Clear registries to a known state before the test.
        crate::actor_names::clear();
        REGISTRY.access(|reg| {
            if let Some(m) = reg.as_mut() {
                m.clear();
            }
        });

        // Register the dispatch type for the fake actor.
        register_dispatch_type(Some(fake_dispatch_e), "ProfiledActor".to_owned());

        // Build a minimal HewActor on the heap.  All fields are zero-initialized
        // (atomics initialised to 0, pointers to null).  `mailbox` is null so
        // snapshot_all skips the mailbox-depth read.  `dispatch` is set to
        // fake_dispatch_e so lookup_dispatch_type returns the registered name.
        //
        // We unregister before the Box is dropped so the registry never holds a
        // dangling pointer.
        let mut actor = Box::new(crate::test_actor::stub_actor());
        actor.id = 0xdead_beef_cafe_1234;
        actor.dispatch = Some(fake_dispatch_e);

        let actor_ptr: *mut HewActor = &raw mut *actor;

        // Register the fake actor so snapshot_all can enumerate it.
        // SAFETY: actor_ptr is valid for the duration of this test.
        unsafe { register(actor_ptr) };

        // Profile snapshot runs against a live dispatch registry — type name
        // must appear in the output.  This is the state BEFORE session_reset()
        // fires (i.e. the correct ordering: profile first, then reset).
        let before_snapshots = snapshot_all();
        let before = before_snapshots
            .iter()
            .find(|s| s.id == actor.id)
            .expect("registered actor must appear in snapshot");
        assert_eq!(
            before.actor_type, "ProfiledActor",
            "snapshot before session_reset must preserve registered type name"
        );

        // Now simulate what session_reset() does: clear the dispatch registry.
        // This is what would happen if hew_sched_shutdown called session_reset()
        // BEFORE maybe_write_on_exit() — the bug being fixed.
        crate::actor_names::clear();

        // After session_reset the same actor snapshot falls back to "Actor".
        // This proves that the ordering matters: profile must run before reset.
        let after_snapshots = snapshot_all();
        let after = after_snapshots
            .iter()
            .find(|s| s.id == actor.id)
            .expect("registered actor must still appear in snapshot");
        assert_eq!(
            after.actor_type, "Actor",
            "snapshot after clear_dispatch_registry must fall back to default"
        );

        // Clean up: unregister before actor is dropped.
        // SAFETY: actor_ptr is still valid; actor has not been freed.
        unsafe { unregister(actor_ptr) };
    }

    /// Removal-of-Blocked invariant: cycling an actor through every valid
    /// state (and through the stale legacy discriminant `3`) must never
    /// surface `"blocked"` on a snapshot.  Discriminant `3` falls through to
    /// the catch-all `"unknown"` label — the variant has been excised from
    /// the runtime enum and the registry's stringifier no longer recognises
    /// it as a real state.
    #[test]
    fn snapshot_never_reports_blocked_state() {
        use std::sync::atomic::Ordering;

        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        crate::actor_names::clear();
        REGISTRY.access(|reg| {
            if let Some(m) = reg.as_mut() {
                m.clear();
            }
        });

        register_dispatch_type(Some(fake_dispatch_e), "CooperativeActor".to_owned());

        let mut actor = Box::new(crate::test_actor::stub_actor());
        actor.id = 0x1234_5678_9abc_def0;
        actor.dispatch = Some(fake_dispatch_e);

        let actor_ptr: *mut HewActor = &raw mut *actor;
        // SAFETY: actor_ptr is valid for the duration of this test.
        unsafe { register(actor_ptr) };

        // Every state the runtime is allowed to transition into, including the
        // repurposed `3` discriminant (formerly the dead `Blocked` variant,
        // now `Suspended`).  The probe asserts that none of these states
        // stringify to "blocked".
        let states: &[(i32, &str)] = &[
            (HewActorState::Idle as i32, "idle"),
            (HewActorState::Runnable as i32, "runnable"),
            (HewActorState::Running as i32, "running"),
            (HewActorState::Suspended as i32, "suspended"),
            (HewActorState::Stopping as i32, "stopping"),
            (HewActorState::Crashing as i32, "crashing"),
            (HewActorState::Crashed as i32, "crashed"),
            (HewActorState::Stopped as i32, "stopped"),
            // Repurposed discriminant — `3` is now Suspended, never "blocked".
            (3, "suspended"),
            // Out-of-range value — catch-all.
            (999, "unknown"),
        ];

        for (raw, expected_label) in states {
            actor.actor_state.store(*raw, Ordering::Relaxed);

            let snaps = snapshot_all();
            let snap = snaps
                .iter()
                .find(|s| s.id == actor.id)
                .expect("registered actor must appear in snapshot");

            assert_ne!(
                snap.state, "blocked",
                "snapshot must never report \"blocked\" (raw state={raw})"
            );
            assert_eq!(
                snap.state, *expected_label,
                "snapshot label for raw state {raw} should be {expected_label}"
            );
        }

        // SAFETY: actor_ptr is still valid; actor has not been freed.
        unsafe { unregister(actor_ptr) };
    }

    unsafe extern "C-unwind" fn fake_dispatch_for_id_lookup(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _s: *mut std::ffi::c_void,
        _m: i32,
        _p: *mut std::ffi::c_void,
        _n: usize,
        _borrow_mode: i32,
    ) -> *mut std::ffi::c_void {
        std::ptr::null_mut()
    }

    /// `lookup_dispatch_for_actor_id` returns the dispatch pointer while an actor is live.
    #[test]
    fn dispatch_for_actor_id_returns_ptr_while_live() {
        let _guard = TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        // Clear registry to known state.
        REGISTRY.access(|reg| {
            if let Some(m) = reg.as_mut() {
                m.clear();
            }
        });

        let mut actor = Box::new(crate::test_actor::stub_actor());
        actor.id = 0x1234_5678_9abc_def0;
        actor.dispatch = Some(fake_dispatch_for_id_lookup);

        let actor_ptr: *mut crate::actor::HewActor = &raw mut *actor;
        // SAFETY: actor_ptr is valid for the duration of this test.
        unsafe { register(actor_ptr) };

        let found = lookup_dispatch_for_actor_id(actor.id);
        assert_eq!(
            found,
            Some(fake_dispatch_for_id_lookup as *const () as usize),
            "dispatch ptr must match while actor is registered"
        );

        // After unregister the lookup returns None.
        // SAFETY: actor_ptr is still valid.
        unsafe { unregister(actor_ptr) };
        let gone = lookup_dispatch_for_actor_id(actor.id);
        assert!(
            gone.is_none(),
            "dispatch ptr must be absent after unregister"
        );
    }
}
