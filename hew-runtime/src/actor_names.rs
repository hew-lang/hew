//! Source names of actor types and their handlers, and which types are
//! `#[background]`, keyed by dispatch function.
//!
//! `HewActor` is `#[repr(C)]` and its layout is fixed by the codegen ABI, so a
//! type name cannot live in it. Generated code instead calls
//! `hew_actor_register_type` once per actor type,
//! `hew_actor_register_background` once per `#[background]` type and
//! `hew_register_handler_name` once per handler before `main` runs. Program-end
//! reports, crash records, observe series, traces and profiles read these
//! tables on every target, with or without the profiler.

use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicBool, Ordering};

use crate::internal::types::HewDispatchFn;
use crate::lifetime::PoisonSafe;

/// The name a report gives an actor whose type was never registered.
pub(crate) const UNNAMED: &str = "Actor";

/// Dispatch function address to Hew type name. Owns names until session reset;
/// lookups clone while holding the lock.
static TYPE_NAMES: PoisonSafe<Option<HashMap<usize, String>>> = PoisonSafe::new(None);

/// `(dispatch function address, message id)` to `Type.handler`. Keyed by both,
/// since actor types share message ids.
static HANDLER_NAMES: PoisonSafe<Option<HashMap<(usize, i32), String>>> = PoisonSafe::new(None);

/// Actor id to supervisor type name. Every supervisor's own actor runs the
/// same dispatch, so its type cannot be keyed by that.
static SUPERVISOR_NAMES: PoisonSafe<Option<HashMap<u64, String>>> = PoisonSafe::new(None);

/// Dispatch function addresses of `#[background]` actor types (HEW-SPEC-2026
/// §5.9.1).
static BACKGROUND_TYPES: PoisonSafe<Option<HashSet<usize>>> = PoisonSafe::new(None);

/// A `#[background]` type was registered: the program's work excludes what
/// such actors do.
static HAS_BACKGROUND: AtomicBool = AtomicBool::new(false);

/// Register the type name of a dispatch function. The last registration wins:
/// a prompt's later line can load code where an unloaded line's was. It also
/// forgets that the earlier type was `#[background]`; the new one's own mark
/// follows its name.
pub fn register_dispatch_type(dispatch_fn: Option<HewDispatchFn>, type_name: String) {
    register_type_addr(dispatch_fn.map_or(0, |f| f as usize), type_name);
}

/// Register the type name of a dispatch function address.
pub(crate) fn register_type_addr(key: usize, type_name: String) {
    if key == 0 {
        return;
    }
    TYPE_NAMES.access(|guard| {
        guard
            .get_or_insert_with(HashMap::new)
            .insert(key, type_name);
    });
    BACKGROUND_TYPES.access(|guard| {
        if let Some(types) = guard.as_mut() {
            types.remove(&key);
        }
    });
}

/// Register `Type.handler` for a message id of a dispatch function. The last
/// registration wins.
pub fn register_handler_name(
    dispatch_fn: Option<HewDispatchFn>,
    msg_type: i32,
    handler_name: String,
) {
    register_handler_addr(
        dispatch_fn.map_or(0, |f| f as usize),
        msg_type,
        handler_name,
    );
}

/// Register `Type.handler` by dispatch function address.
pub(crate) fn register_handler_addr(key: usize, msg_type: i32, handler_name: String) {
    if key == 0 {
        return;
    }
    HANDLER_NAMES.access(|guard| {
        guard
            .get_or_insert_with(HashMap::new)
            .insert((key, msg_type), handler_name);
    });
}

/// The registered type name of a dispatch function address. The copy is made
/// under the lock, so a concurrent [`clear`] cannot free it mid-copy.
#[must_use]
pub(crate) fn registered_type(dispatch: usize) -> Option<String> {
    copy_type(dispatch, str::to_owned)
}

fn copy_type(dispatch: usize, copy: impl FnOnce(&str) -> String) -> Option<String> {
    if dispatch == 0 {
        return None;
    }
    TYPE_NAMES.access(|guard| {
        let name = guard.as_ref()?.get(&dispatch)?;
        Some(copy(name))
    })
}

/// Names a supervisor's own actor until it is dropped.
#[derive(Debug)]
pub(crate) struct SupervisorName(u64);

impl SupervisorName {
    pub(crate) fn register(actor_id: u64, name: String) -> Self {
        SUPERVISOR_NAMES.access(|guard| {
            guard
                .get_or_insert_with(HashMap::new)
                .insert(actor_id, name);
        });
        Self(actor_id)
    }
}

impl Drop for SupervisorName {
    fn drop(&mut self) {
        SUPERVISOR_NAMES.access(|guard| {
            if let Some(names) = guard.as_mut() {
                names.remove(&self.0);
            }
        });
    }
}

/// The type name of the live supervisor whose own actor is `actor_id`.
#[must_use]
pub(crate) fn supervisor_name(actor_id: u64) -> Option<String> {
    SUPERVISOR_NAMES.access(|guard| guard.as_ref()?.get(&actor_id).cloned())
}

/// The type name of `actor`: its actor type, or its supervisor's.
#[must_use]
pub(crate) fn type_of(actor: &crate::actor::HewActor) -> Option<String> {
    match actor.dispatch {
        Some(dispatch) => registered_type(dispatch as usize),
        None => supervisor_name(actor.id),
    }
}

/// Mark the actor type of a dispatch function address `#[background]`.
pub(crate) fn register_background_addr(key: usize) {
    if key == 0 {
        return;
    }
    BACKGROUND_TYPES.access(|guard| {
        guard.get_or_insert_with(HashSet::new).insert(key);
    });
    HAS_BACKGROUND.store(true, Ordering::Release);
}

/// Whether the actor type of a dispatch function address is `#[background]`.
#[must_use]
pub(crate) fn is_background(dispatch: usize) -> bool {
    dispatch != 0
        && has_background()
        && BACKGROUND_TYPES
            .access(|guard| guard.as_ref().is_some_and(|set| set.contains(&dispatch)))
}

/// Whether the program declares a `#[background]` actor type. Types register
/// before `main` runs, so no actor exists before this holds.
#[must_use]
pub(crate) fn has_background() -> bool {
    HAS_BACKGROUND.load(Ordering::Acquire)
}

/// The type name of a dispatch function address, or [`UNNAMED`].
#[must_use]
pub fn type_name(dispatch: usize) -> String {
    registered_type(dispatch).unwrap_or_else(|| UNNAMED.to_owned())
}

/// The type name of a dispatch function, or [`UNNAMED`].
#[must_use]
pub fn type_name_of(dispatch_fn: Option<HewDispatchFn>) -> String {
    type_name(dispatch_fn.map_or(0, |f| f as usize))
}

/// The registered `Type.handler` of a message id.
#[must_use]
pub fn handler_name(dispatch: usize, msg_type: i32) -> Option<String> {
    if dispatch == 0 {
        return None;
    }
    HANDLER_NAMES.access(|guard| {
        guard
            .as_ref()
            .and_then(|map| map.get(&(dispatch, msg_type)).cloned())
    })
}

/// Forget every registered name: a new program is about to load.
#[cfg_attr(
    target_arch = "wasm32",
    allow(dead_code, reason = "a guest is one program")
)]
pub(crate) fn clear() {
    TYPE_NAMES.access(|guard| {
        if let Some(map) = guard.as_mut() {
            map.clear();
        }
    });
    HANDLER_NAMES.access(|guard| {
        if let Some(map) = guard.as_mut() {
            map.clear();
        }
    });
    SUPERVISOR_NAMES.access(|guard| {
        if let Some(map) = guard.as_mut() {
            map.clear();
        }
    });
    BACKGROUND_TYPES.access(|guard| {
        if let Some(set) = guard.as_mut() {
            set.clear();
        }
    });
    HAS_BACKGROUND.store(false, Ordering::Release);
}

/// Register the session reset that forgets names. Once-guarded.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn register_reset_hook() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| crate::session::register_reset_hook(clear));
}

/// Register a Hew actor type name for a dispatch function.
///
/// Generated code calls this once per actor type before `main` runs, so
/// reports name the type instead of the generic `"Actor"`. A later call
/// for the same `dispatch` replaces the name.
///
/// # Safety
///
/// `name` must be null or point to a NUL-terminated string that lives for the
/// call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_register_type(
    dispatch: *const std::ffi::c_void,
    name: *const std::ffi::c_char,
) {
    if name.is_null() || dispatch.is_null() {
        return;
    }
    // SAFETY: the caller supplies a NUL-terminated string.
    let Ok(name) = unsafe { std::ffi::CStr::from_ptr(name) }.to_str() else {
        return;
    };
    register_type_addr(dispatch as usize, name.to_owned());
}

/// Mark the actor type of a dispatch function `#[background]`: its turns,
/// waits and timers are not the program's work, and it is terminated when the
/// program is done (HEW-SPEC-2026 §5.9.1).
///
/// Generated code calls this once per `#[background]` type before `main`
/// runs, before any actor of the type is constructed.
#[no_mangle]
pub extern "C" fn hew_actor_register_background(dispatch: *const std::ffi::c_void) {
    register_background_addr(dispatch as usize);
}

/// Register a `"Type.handler"` name for a message id of a dispatch function.
///
/// Generated code calls this once per handler before `main` runs. The key is
/// `(dispatch, msg_type)`, which is unambiguous when actor types share message
/// ids.
///
/// # Safety
///
/// `name` must be null or point to a NUL-terminated string that lives for the
/// call.
#[no_mangle]
pub unsafe extern "C" fn hew_register_handler_name(
    dispatch: *const std::ffi::c_void,
    msg_type: i32,
    name: *const std::ffi::c_char,
) {
    if name.is_null() || dispatch.is_null() {
        return;
    }
    // SAFETY: the caller supplies a NUL-terminated string.
    let Ok(name) = unsafe { std::ffi::CStr::from_ptr(name) }.to_str() else {
        return;
    };
    register_handler_addr(dispatch as usize, msg_type, name.to_owned());
}

/// Serialize tests that clear the shared tables.
// INTENTIONAL: a raw Mutex is a short-lived test barrier.
#[cfg(test)]
static TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

/// Hold while a test registers names and clears them.
#[cfg(test)]
pub(crate) fn lock_for_test() -> std::sync::MutexGuard<'static, ()> {
    TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

#[cfg(test)]
mod tests {
    use super::*;

    macro_rules! fake_dispatch {
        ($($name:ident),*) => {$(
            unsafe extern "C-unwind" fn $name(
                _ctx: *mut crate::execution_context::HewExecutionContext,
                _s: *mut std::ffi::c_void,
                _m: i32,
                _p: *mut std::ffi::c_void,
                _n: usize,
                _borrow_mode: i32,
            ) -> *mut std::ffi::c_void {
                std::ptr::null_mut()
            }
        )*};
    }

    fake_dispatch!(
        registered,
        unregistered,
        named_actor,
        overwritten,
        cleared,
        reclaimed,
        retained,
        raced
    );

    #[test]
    fn a_registered_dispatch_names_its_type() {
        let _lock = lock_for_test();
        register_dispatch_type(Some(registered), "MyCounter".to_owned());
        assert_eq!(type_name_of(Some(registered)), "MyCounter");
        assert_eq!(type_name_of(None), UNNAMED);
    }

    #[test]
    fn a_type_named_actor_is_distinct_from_an_unregistered_one() {
        let _lock = lock_for_test();
        assert_eq!(registered_type(unregistered as *const () as usize), None);
        register_dispatch_type(Some(named_actor), "Actor".to_owned());
        assert_eq!(
            registered_type(named_actor as *const () as usize),
            Some("Actor".to_owned())
        );
    }

    #[test]
    fn the_last_registration_wins() {
        let _lock = lock_for_test();
        register_dispatch_type(Some(overwritten), "TypeA".to_owned());
        register_dispatch_type(Some(overwritten), "TypeB".to_owned());
        assert_eq!(type_name_of(Some(overwritten)), "TypeB");
    }

    #[test]
    fn a_later_type_is_background_only_by_its_own_mark() {
        let _lock = lock_for_test();
        let key = overwritten as *const () as usize;
        register_type_addr(key, "Ticker".to_owned());
        register_background_addr(key);
        assert!(is_background(key));
        register_type_addr(key, "Worker".to_owned());
        assert!(!is_background(key));
    }

    #[test]
    fn a_clear_forgets_types_and_handlers() {
        let _lock = lock_for_test();
        register_dispatch_type(Some(cleared), "MyWidget".to_owned());
        register_handler_name(Some(cleared), 3, "MyWidget.poke".to_owned());
        let key = cleared as *const () as usize;
        assert_eq!(handler_name(key, 3).as_deref(), Some("MyWidget.poke"));
        clear();
        assert_eq!(type_name_of(Some(cleared)), UNNAMED);
        assert_eq!(handler_name(key, 3), None);
    }

    /// Repeated registration and reset releases the owned names.
    #[test]
    fn a_clear_releases_owned_names() {
        let _lock = lock_for_test();
        for _ in 0..16 {
            register_dispatch_type(Some(reclaimed), "ReclaimedActor".to_owned());
            assert_eq!(type_name_of(Some(reclaimed)), "ReclaimedActor");
            clear();
            assert_eq!(type_name_of(Some(reclaimed)), UNNAMED);
        }
    }

    /// A looked-up name is owned and survives a later clear.
    #[test]
    fn a_looked_up_name_outlives_a_clear() {
        let _lock = lock_for_test();
        register_dispatch_type(Some(retained), "RetainedViaLookup".to_owned());
        let name = type_name_of(Some(retained));
        clear();
        assert_eq!(name, "RetainedViaLookup");
    }

    /// A clear cannot reclaim a name between its lookup and its copy: the
    /// copy is made while the table's lock is held.
    #[test]
    fn a_lookup_is_safe_against_a_concurrent_clear() {
        let _lock = lock_for_test();
        let key = raced as *const () as usize;
        register_dispatch_type(Some(raced), "RacedActor".to_owned());
        let name = copy_type(key, |borrowed| {
            // A clear tried while the copier holds the borrowed name must not
            // get in: an unlocked copy would admit it.
            let writer = std::thread::spawn(|| TYPE_NAMES.try_access(|_| ()));
            assert_eq!(writer.join().unwrap(), None, "a clear took the copy lock");
            borrowed.to_owned()
        });
        clear();
        assert_eq!(name.as_deref(), Some("RacedActor"));
        assert_eq!(type_name(key), UNNAMED);
    }
}
