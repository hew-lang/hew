//! Per-actor, per-error-kind slot.
//!
//! Hew actors run on a pooled, work-stealing cooperative scheduler.  An actor
//! that calls a parser or network FFI entry point and is then parked may be
//! resumed on a different OS thread.  A plain `thread_local!` error slot would
//! therefore drift: the `*_last_error` accessor on the new thread would read
//! either an empty slot or another actor's error.
//!
//! This module stores error slots directly on the active actor when dispatched
//! and falls back to thread-local storage for non-actor threads:
//!
//! - When a Hew actor is currently dispatched
//!   (`!actor::current_actor_silent().is_null()`), the slot is stored in
//!   [`ActorParseErrors`] embedded directly on [`crate::actor::HewActor`].
//!   Each value keeps metadata and detail together so consumers cannot observe
//!   mismatched halves, and each error kind has its own entry so a data value error
//!   cannot clear an XML error and vice versa.  The inner map is allocated
//!   lazily (`None` until an actor records an error), so actors that never hit
//!   an error pay zero heap overhead and no global lock is ever acquired.
//! - When called from outside any actor (main, test, blocking-pool helper),
//!   `current_actor_silent()` returns null and the slot falls back to a
//!   `thread_local!` map so non-actor callers remain isolated from each other
//!   and across error kinds.
//!
//! The routing decision uses the SILENT probe deliberately: falling back to
//! the thread-local slot is an expected, non-error condition, so it must not
//! write "execution context not installed" into the generic last-error slot
//! and destroy an unrelated real error.
//!
//! # Slot lifecycle
//!
//! Actor-owned entries are removed:
//! - On each successful operation (the caller invokes [`clear_error`]).
//! - On actor cleanup, via [`ActorParseErrors::clear_all`] from
//!   `actor::prepare_quiescent_actor_for_cleanup`, and automatically when
//!   `HewActor` is dropped.
//!
//! # FFI contract
//!
//! The `*_last_error` C ABI families keep out-of-band error retrieval rather
//! than changing existing FFI signatures to out-parameters; storing the slots
//! directly on `HewActor` gives lock-free cross-actor isolation and automatic
//! lifetime reclamation under that ABI.

use std::collections::HashMap;

use crate::runtime_sync::InlineMutex;

// ── Error-kind discriminant ──────────────────────────────────────────────────

/// Identifies which error type owns an error slot entry.
///
/// Adding a new error kind requires: (1) adding a variant here, and (2) passing
/// it at every `set_error` / `clear_error` / `get_error` call site. Actor
/// teardown reclaims every kind automatically via [`ActorParseErrors::clear_all`]
/// and `HewActor`'s drop.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ErrorSlotKind {
    DataValue,
    Compress,
    Msgpack,
    Xml,
    Quic,
    Tls,
    Smtp,
    Http,
    Websocket,
    Jwt,
    Dns,
    TlsConnect,
    QuicWait,
    Url,
    Password,
    CryptoRandom,
    EncryptOpen,
    EncryptSeal,
}

// ── Per-actor error storage ─────────────────────────────────────────────────

/// Classification and numeric context belonging to one diagnostic.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ErrorMetadata {
    pub kind: i32,
    pub errno: i64,
    pub limit: i64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct ErrorSlotValue {
    metadata: ErrorMetadata,
    detail: String,
}

/// Actor-owned per-error-kind slot table embedded on [`crate::actor::HewActor`].
///
/// Lazily initialized (`None` until an actor records its first error) so
/// error-free actors incur zero heap allocation. The lock keeps its state
/// inline, so taking it allocates nothing on any target, and keeps
/// `HewActor: Sync` sound under concurrent inspection or teardown.
#[derive(Debug)]
pub(crate) struct ActorParseErrors {
    #[expect(
        clippy::box_collection,
        reason = "every actor carries this field and few ever record an error"
    )]
    slots: InlineMutex<Option<Box<HashMap<ErrorSlotKind, ErrorSlotValue>>>>,
}

impl ActorParseErrors {
    /// Construct an empty, unallocated error slot table.
    pub(crate) const fn new() -> Self {
        Self {
            slots: InlineMutex::new(None),
        }
    }

    fn set(&self, kind: ErrorSlotKind, value: ErrorSlotValue) {
        self.slots
            .lock()
            .get_or_insert_with(Box::default)
            .insert(kind, value);
    }

    fn read<T>(
        &self,
        kind: ErrorSlotKind,
        project: impl FnOnce(&ErrorSlotValue) -> T,
    ) -> Option<T> {
        self.slots.lock().as_ref()?.get(&kind).map(project)
    }

    fn clear(&self, kind: ErrorSlotKind) {
        if let Some(map) = self.slots.lock().as_mut() {
            map.remove(&kind);
        }
    }

    /// Release all recorded error entries for this actor.
    pub(crate) fn clear_all(&self) {
        *self.slots.lock() = None;
    }
}

// ── Per-thread fallback (non-actor callers) ─────────────────────────────────

thread_local! {
    /// Per-error-kind slot for callers outside any Hew actor context.
    ///
    /// Keyed by [`ErrorSlotKind`] so that non-actor callers cannot alias each
    /// other's errors across error types, matching the per-actor-slot invariant.
    static THREAD_PARSE_ERROR: std::cell::RefCell<HashMap<ErrorSlotKind, ErrorSlotValue>> =
        std::cell::RefCell::new(HashMap::new());
}

// An offloaded call may set or clear a named slot. Neither action may
// affect the pool worker or other slots on the caller. An absent key means
// untouched, while an explicit None clears a previous error on success.
pub(crate) type SlotChanges = Vec<(ErrorSlotKind, Option<ErrorSlotValue>)>;

thread_local! {
    static OFFLOAD_CHANGES: std::cell::RefCell<Option<SlotChanges>> = const { std::cell::RefCell::new(None) };
}

/// Isolate the synchronous extern thunk, including the inline fallback.
pub(crate) fn capture_offload(run: impl FnOnce()) -> SlotChanges {
    let previous = OFFLOAD_CHANGES.replace(Some(Vec::new()));
    run();
    OFFLOAD_CHANGES.replace(previous).unwrap_or_default()
}

pub(crate) fn restore_offload(changes: &SlotChanges) {
    for (kind, value) in changes {
        store(*kind, value.clone());
    }
}

/// Record `msg` as the most recent error for `kind` in the current
/// logical context (actor or thread).
pub fn set_error(kind: ErrorSlotKind, msg: impl Into<String>) {
    set_error_with_errno(kind, 0, msg);
}

/// Record an errno and detail together in the current logical context.
///
/// Both values share one actor-aware authority so a scheduler migration cannot
/// pair an errno from one actor with the detail from another.
pub fn set_error_with_errno(kind: ErrorSlotKind, errno: i64, msg: impl Into<String>) {
    set_error_with_metadata(
        kind,
        ErrorMetadata {
            errno,
            ..ErrorMetadata::default()
        },
        msg,
    );
}

/// Publish the diagnostic and its full classification in one write.
pub fn set_error_with_metadata(
    kind: ErrorSlotKind,
    metadata: ErrorMetadata,
    msg: impl Into<String>,
) {
    store(
        kind,
        Some(ErrorSlotValue {
            metadata,
            detail: msg.into(),
        }),
    );
}

/// Clear the error for the current logical context.
pub fn clear_error(kind: ErrorSlotKind) {
    store(kind, None);
}

fn store(kind: ErrorSlotKind, value: Option<ErrorSlotValue>) {
    OFFLOAD_CHANGES.with_borrow_mut(|changes| {
        if let Some(changes) = changes {
            if let Some((_, previous)) = changes.iter_mut().find(|(slot, _)| *slot == kind) {
                *previous = value;
            } else {
                changes.push((kind, value));
            }
            return;
        }
        let actor = crate::actor::current_actor_silent();
        if actor.is_null() {
            THREAD_PARSE_ERROR.with_borrow_mut(|slots| match value {
                Some(value) => slots.insert(kind, value),
                None => slots.remove(&kind),
            });
        } else {
            // SAFETY: the installed context keeps the actor live for this dispatch.
            let slots = unsafe { &(*actor).parse_errors };
            match value {
                Some(value) => slots.set(kind, value),
                None => slots.clear(kind),
            }
        }
    });
}

fn read<T>(kind: ErrorSlotKind, project: impl FnOnce(&ErrorSlotValue) -> T) -> Option<T> {
    OFFLOAD_CHANGES.with_borrow(|changes| {
        if let Some(changes) = changes {
            let (_, value) = changes.iter().find(|(slot, _)| *slot == kind)?;
            return value.as_ref().map(project);
        }
        let actor = crate::actor::current_actor_silent();
        if actor.is_null() {
            THREAD_PARSE_ERROR.with_borrow(|slots| slots.get(&kind).map(project))
        } else {
            // SAFETY: the installed context keeps the actor live for this dispatch.
            unsafe { &*actor }.parse_errors.read(kind, project)
        }
    })
}

/// Return an owned copy of the last diagnostic in the current logical context.
#[must_use]
pub fn get_error(kind: ErrorSlotKind) -> Option<String> {
    read(kind, |value| value.detail.clone())
}

/// Return the errno paired with the last error for `kind`, or 0 when absent.
#[must_use]
pub fn get_errno(kind: ErrorSlotKind) -> i64 {
    get_metadata(kind).errno
}

/// Read the numeric fields without copying the diagnostic text.
#[must_use]
pub fn get_metadata(kind: ErrorSlotKind) -> ErrorMetadata {
    read(kind, |value| value.metadata).unwrap_or_default()
}

/// Take this thread's parse errors, for a turn about to park.
pub(crate) fn take_for_park() -> HashMap<ErrorSlotKind, ErrorSlotValue> {
    THREAD_PARSE_ERROR.with(|slots| std::mem::take(&mut *slots.borrow_mut()))
}

/// Give a resumed turn back the parse errors it parked with.
pub(crate) fn restore_after_park(errors: HashMap<ErrorSlotKind, ErrorSlotValue>) {
    THREAD_PARSE_ERROR.with(|slots| *slots.borrow_mut() = errors);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Read the process-generic last-error slot as an owned string.
    fn generic_last_error() -> Option<String> {
        let ptr = crate::hew_last_error();
        if ptr.is_null() {
            return None;
        }
        // SAFETY: hew_last_error returned a non-null, NUL-terminated C string
        // owned by the thread-local slot; it stays valid until the next write.
        Some(
            unsafe { std::ffi::CStr::from_ptr(ptr) }
                .to_string_lossy()
                .into_owned(),
        )
    }

    /// Force a non-actor context for the duration of a closure, restoring the
    /// previous execution context afterwards.
    fn with_no_execution_context(f: impl FnOnce()) {
        let prev = crate::execution_context::set_current_context(std::ptr::null_mut());
        f();
        let _ = crate::execution_context::set_current_context(prev);
    }

    /// A non-actor `get_error` fallback lookup is an
    /// expected condition, so it must return `None` for an empty slot AND leave
    /// a prior real generic error intact — not clobber it with
    /// "execution context not installed".
    #[test]
    fn nonactor_get_error_preserves_generic_last_error() {
        with_no_execution_context(|| {
            crate::set_last_error("prior real error");
            assert_eq!(get_error(ErrorSlotKind::Msgpack), None);
            assert_eq!(
                generic_last_error().as_deref(),
                Some("prior real error"),
                "non-actor get_error must not clobber the generic last-error slot"
            );
            crate::hew_clear_error();
        });
    }

    /// Same invariant for `set_error`: routing to the thread-local slot must
    /// not disturb the generic last-error slot.
    #[test]
    fn nonactor_set_error_preserves_generic_last_error() {
        with_no_execution_context(|| {
            crate::set_last_error("prior real error");
            set_error(ErrorSlotKind::Msgpack, "msgpack parse failed");
            assert_eq!(
                generic_last_error().as_deref(),
                Some("prior real error"),
                "non-actor set_error must not clobber the generic last-error slot"
            );
            clear_error(ErrorSlotKind::Msgpack);
            crate::hew_clear_error();
        });
    }

    /// Same invariant for `clear_error`.
    #[test]
    fn nonactor_clear_error_preserves_generic_last_error() {
        with_no_execution_context(|| {
            crate::set_last_error("prior real error");
            clear_error(ErrorSlotKind::Msgpack);
            assert_eq!(
                generic_last_error().as_deref(),
                Some("prior real error"),
                "non-actor clear_error must not clobber the generic last-error slot"
            );
            crate::hew_clear_error();
        });
    }

    /// From a clean generic slot, the routing probe inside set/clear/get must
    /// write nothing at all — the slot stays null, not merely unchanged.
    #[test]
    fn nonactor_probe_writes_no_generic_error_from_clean_slot() {
        with_no_execution_context(|| {
            crate::hew_clear_error();
            set_error(ErrorSlotKind::DataValue, "data value parse failed");
            assert_eq!(
                generic_last_error(),
                None,
                "set_error routing probe wrote the generic slot"
            );
            assert_eq!(
                get_error(ErrorSlotKind::DataValue).as_deref(),
                Some("data value parse failed")
            );
            assert_eq!(
                generic_last_error(),
                None,
                "get_error routing probe wrote the generic slot"
            );
            clear_error(ErrorSlotKind::DataValue);
            assert_eq!(
                generic_last_error(),
                None,
                "clear_error routing probe wrote the generic slot"
            );
            assert_eq!(get_error(ErrorSlotKind::DataValue), None);
        });
    }

    /// A slot set and retrieved within the same non-actor thread returns the
    /// same string for the same error kind.
    #[test]
    fn thread_fallback_set_get_clear() {
        set_error(ErrorSlotKind::Compress, "test error");
        assert_eq!(
            get_error(ErrorSlotKind::Compress).as_deref(),
            Some("test error")
        );
        clear_error(ErrorSlotKind::Compress);
        assert_eq!(get_error(ErrorSlotKind::Compress), None);
    }

    /// Different error kinds have independent TLS slots — a data value error does not
    /// clear or overwrite an XML error.
    #[test]
    fn thread_fallback_parsers_are_independent() {
        // Use large IDs unlikely to collide with other test state.
        set_error(ErrorSlotKind::Xml, "XML error");
        set_error(ErrorSlotKind::DataValue, "data value error");

        assert_eq!(
            get_error(ErrorSlotKind::Xml).as_deref(),
            Some("XML error"),
            "XML error should not be overwritten by data value write"
        );
        assert_eq!(
            get_error(ErrorSlotKind::DataValue).as_deref(),
            Some("data value error"),
        );

        // Clearing the data value slot must not touch XML.
        clear_error(ErrorSlotKind::DataValue);
        assert_eq!(
            get_error(ErrorSlotKind::Xml).as_deref(),
            Some("XML error"),
            "XML error must survive data value clear"
        );

        clear_error(ErrorSlotKind::Xml);
    }

    /// A slot written on thread A while actor X is installed is visible on
    /// thread B when actor X resumes there — simulating an actor migrating
    /// across scheduler workers.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn actor_slot_error_survives_thread_migration() {
        let mut actor = Box::new(crate::test_actor::stub_actor());
        let actor_addr = (&raw mut *actor) as usize;

        let barrier = std::sync::Arc::new(std::sync::Barrier::new(2));
        let barrier2 = barrier.clone();

        let handle = std::thread::spawn(move || {
            barrier2.wait();
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: actor_addr as *mut crate::actor::HewActor,
                    ..Default::default()
                },
            );
            (
                get_error(ErrorSlotKind::Compress),
                get_errno(ErrorSlotKind::Compress),
            )
        });

        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *actor,
                    ..Default::default()
                },
            );
            set_error_with_errno(ErrorSlotKind::Compress, 17, "cross-thread error");
        }
        barrier.wait();

        let (detail, errno) = handle.join().expect("thread B panicked");
        assert_eq!(detail.as_deref(), Some("cross-thread error"));
        assert_eq!(errno, 17);
    }

    /// Two different actors have independent error slots for the same parser.
    #[test]
    fn separate_actors_have_independent_slots() {
        let mut actor_a = Box::new(crate::test_actor::stub_actor());
        let mut actor_b = Box::new(crate::test_actor::stub_actor());

        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *actor_a,
                    ..Default::default()
                },
            );
            set_error(ErrorSlotKind::DataValue, "error for A");
        }
        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *actor_b,
                    ..Default::default()
                },
            );
            set_error(ErrorSlotKind::DataValue, "error for B");
            assert_eq!(
                get_error(ErrorSlotKind::DataValue).as_deref(),
                Some("error for B")
            );
        }
        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *actor_a,
                    ..Default::default()
                },
            );
            assert_eq!(
                get_error(ErrorSlotKind::DataValue).as_deref(),
                Some("error for A")
            );
        }
    }

    /// Slots for different parsers on the same actor are independent.
    /// Writing or clearing a YAML error must not disturb TOML or JSON errors.
    #[test]
    fn actor_cross_parser_slots_are_independent() {
        let mut actor = Box::new(crate::test_actor::stub_actor());
        let _ctx = crate::execution_context::TestExecutionContext::install(
            crate::execution_context::HewExecutionContext {
                actor: &raw mut *actor,
                ..Default::default()
            },
        );

        set_error(ErrorSlotKind::Compress, "compress error");
        set_error(ErrorSlotKind::Msgpack, "msgpack error");
        set_error(ErrorSlotKind::DataValue, "data value success — cleared");

        clear_error(ErrorSlotKind::DataValue);

        assert_eq!(
            get_error(ErrorSlotKind::Compress).as_deref(),
            Some("compress error"),
            "compress error must survive data value clear"
        );
        assert_eq!(
            get_error(ErrorSlotKind::Msgpack).as_deref(),
            Some("msgpack error"),
            "msgpack error must survive data value clear"
        );
        assert_eq!(
            get_error(ErrorSlotKind::DataValue),
            None,
            "yaml slot must be cleared"
        );

        actor.parse_errors.clear_all();
        assert_eq!(get_error(ErrorSlotKind::Compress), None);
        assert_eq!(get_error(ErrorSlotKind::Msgpack), None);
    }

    /// Clearing one actor's error slots does not touch another actor's slots.
    #[test]
    fn clear_all_does_not_touch_other_actors() {
        let mut target = Box::new(crate::test_actor::stub_actor());
        let mut other = Box::new(crate::test_actor::stub_actor());

        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *target,
                    ..Default::default()
                },
            );
            set_error(ErrorSlotKind::Xml, "target XML");
            set_error(ErrorSlotKind::Msgpack, "target msgpack");
        }
        {
            let _ctx = crate::execution_context::TestExecutionContext::install(
                crate::execution_context::HewExecutionContext {
                    actor: &raw mut *other,
                    ..Default::default()
                },
            );
            set_error(ErrorSlotKind::Compress, "other compress");
        }

        target.parse_errors.clear_all();

        assert_eq!(
            target
                .parse_errors
                .read(ErrorSlotKind::Xml, |value| value.detail.clone()),
            None
        );
        assert_eq!(
            target
                .parse_errors
                .read(ErrorSlotKind::Msgpack, |value| value.detail.clone()),
            None
        );
        assert_eq!(
            other
                .parse_errors
                .read(ErrorSlotKind::Compress, |value| value.detail.clone())
                .as_deref(),
            Some("other compress"),
            "unrelated actor entry must survive"
        );
    }
}
