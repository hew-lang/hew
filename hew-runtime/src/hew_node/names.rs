//! Actor names: `Node.register`, `Node.unregister` and `whereis<A>`.
//!
//! A runtime keeps one table of names. Each entry holds a handle value of the
//! registered actor, supervisor role or actor role, and the identity of the
//! actor type it was registered as. `whereis<A>` answers from this table alone
//! and compares that identity with `A`, so a name never yields a handle of a
//! type it was not registered as.
//!
//! Registration does not need a node. Once a node is running, a name is also
//! published to the cluster registry as a `Location`; names registered before
//! `Node.start` are published when it starts. A handle value does not keep its
//! actor alive, so a name whose actor has ended answers `NotFound` and is
//! dropped.

use std::ffi::{c_int, CString};
use std::sync::Mutex;

use hew_cabi::string::{string_as_str, HewString};
use rustc_hash::FxHashMap;

use crate::lifetime::local_handles::{
    current_handles, hew_actor_handle_release, hew_actor_handle_retain, HewLocalPidId,
};
use crate::util::MutexExt;

/// `Node.register` outcomes, matching `RegisterError`'s variant order after 0.
pub const REGISTER_OK: c_int = 0;
/// `RegisterError.InvalidName`: empty, or holding a NUL.
pub const REGISTER_INVALID_NAME: c_int = 1;
/// `RegisterError.Dead`: the actor has ended.
pub const REGISTER_DEAD: c_int = 2;

/// `whereis` outcomes.
pub const WHEREIS_OK: c_int = 0;
/// `LookupError.NotFound`.
pub const WHEREIS_NOT_FOUND: c_int = 1;
/// `LookupError.TypeMismatch`.
pub const WHEREIS_TYPE_MISMATCH: c_int = 2;

struct Entry {
    /// A retained handle value; the table releases it when the name moves.
    handle: HewLocalPidId,
    /// The registered actor type's identity.
    ty: u64,
}

/// One runtime's names.
#[derive(Default)]
pub(crate) struct LocalNames {
    entries: Mutex<FxHashMap<Box<str>, Entry>>,
}

impl LocalNames {
    /// Every name with its handle, for publication when a node starts.
    fn snapshot(&self) -> Vec<(Box<str>, HewLocalPidId)> {
        self.entries
            .lock_or_recover()
            .iter()
            .map(|(name, entry)| (name.clone(), entry.handle))
            .collect()
    }
}

/// Whether `handle` still names a running actor or a live role.
fn live(handle: HewLocalPidId) -> bool {
    if handle.actor_address().is_some() {
        return crate::lifetime::live_actors::resolve_token(handle).is_some();
    }
    crate::lifetime::local_handles::current_actor_role_root(handle)
        .is_some_and(crate::supervisor::actor_role_authority_live)
}

fn valid_name(name: &str) -> bool {
    !name.is_empty() && !name.contains('\0')
}

/// Publish `name` to the running node's cluster registry, if there is one.
fn publish(name: &str, handle: HewLocalPidId) {
    let Ok(name) = CString::new(name) else {
        return;
    };
    let Some(location) = super::service_api::local_actor_identity(handle) else {
        return;
    };
    let observer = super::with_current_node_read(|current| {
        // SAFETY: the current-node read guard pins the node and its registry.
        let node = unsafe { (*current as *const super::HewNode).as_ref() }?;
        if node.state.load(std::sync::atomic::Ordering::Acquire) != super::NODE_STATE_RUNNING
            || node.auth.node_identity() != Some(location.node())
            || node.auth.session_incarnation() != Some(location.incarnation())
        {
            return None;
        }
        // SAFETY: the node is pinned and the owned name remains live.
        unsafe { super::register_location(node, name.as_ptr(), location) }.1
    });
    if let Some(observer) = observer {
        observer.notify();
    }
}

/// Withdraw `name` from the running node's cluster registry, if there is one.
fn withdraw(name: &str) {
    let Ok(name) = CString::new(name) else {
        return;
    };
    super::with_current_node_read(|current| {
        let node = *current as *mut super::HewNode;
        if !node.is_null() {
            // SAFETY: the read guard pins the node; the name is a live C string.
            unsafe { super::hew_node_unregister(node, name.as_ptr()) };
        }
    });
}

/// Publish every name registered before the node started.
pub(crate) fn publish_all() {
    let Some(handles) = current_handles() else {
        return;
    };
    for (name, handle) in handles.names.snapshot() {
        if live(handle) {
            publish(&name, handle);
        }
    }
}

/// `Node.register(name, actor)`: bind `name` to `handle` as an actor of type `ty`.
///
/// # Safety
///
/// `name` must be null or a live managed string, and `handle` a handle value
/// the caller holds.
#[no_mangle]
pub unsafe extern "C" fn hew_node_name_register(
    name: *const HewString,
    handle: HewLocalPidId,
    ty: u64,
) -> c_int {
    // SAFETY: the caller lends a live managed string for this call.
    let name = unsafe { string_as_str(name) };
    if !valid_name(name) {
        return REGISTER_INVALID_NAME;
    }
    if !live(handle) {
        return REGISTER_DEAD;
    }
    let Some(handles) = current_handles() else {
        return REGISTER_DEAD;
    };
    let retained = hew_actor_handle_retain(handle);
    let replaced = handles.names.entries.lock_or_recover().insert(
        name.into(),
        Entry {
            handle: retained,
            ty,
        },
    );
    if let Some(replaced) = replaced {
        hew_actor_handle_release(replaced.handle);
    }
    publish(name, handle);
    REGISTER_OK
}

/// `Node.unregister(name)`: remove `name`, here and from the cluster registry.
///
/// # Safety
///
/// `name` must be null or a live managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_node_name_unregister(name: *const HewString) {
    // SAFETY: the caller lends a live managed string for this call.
    let name = unsafe { string_as_str(name) };
    let removed =
        current_handles().and_then(|handles| handles.names.entries.lock_or_recover().remove(name));
    if let Some(removed) = removed {
        hew_actor_handle_release(removed.handle);
    }
    withdraw(name);
}

/// `whereis<A>(name)`: the handle registered under `name` as type `ty`.
///
/// On success `out` receives a handle value the caller owns.
///
/// # Safety
///
/// `name` must be null or a live managed string and `out` writable.
#[no_mangle]
pub unsafe extern "C" fn hew_node_name_whereis(
    name: *const HewString,
    ty: u64,
    out: *mut HewLocalPidId,
) -> c_int {
    // SAFETY: the caller lends a live managed string for this call.
    let name = unsafe { string_as_str(name) };
    let Some(handles) = current_handles() else {
        return WHEREIS_NOT_FOUND;
    };
    let mut entries = handles.names.entries.lock_or_recover();
    let Some(entry) = entries.get(name) else {
        return WHEREIS_NOT_FOUND;
    };
    if !live(entry.handle) {
        let ended = entries.remove(name).map(|entry| entry.handle);
        drop(entries);
        if let Some(ended) = ended {
            hew_actor_handle_release(ended);
        }
        return WHEREIS_NOT_FOUND;
    }
    if entry.ty != ty {
        return WHEREIS_TYPE_MISMATCH;
    }
    // Retain under the table's lock, so a racing unregister cannot release
    // the table's handle value first.
    let handle = hew_actor_handle_retain(entry.handle);
    drop(entries);
    // SAFETY: the caller provides writable output storage.
    unsafe { out.write(handle) };
    WHEREIS_OK
}
