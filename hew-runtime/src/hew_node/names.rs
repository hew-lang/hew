//! Process-local publication leases. Only cluster visibility advertises a
//! location. A filtered name is disclosed only by an admitted lookup.

use std::ffi::{c_int, CString};
use std::sync::atomic::AtomicBool;
use std::sync::{Arc, Mutex};

use hew_cabi::callable::HewCallableValue;
use hew_cabi::string::{string_as_str, HewString};
use hew_codec::contract::Contract;
use rustc_hash::FxHashMap;

use super::AskError;
use crate::callable::BorrowedInvocation;
use crate::coro_root::with_root_invocation;
use crate::coro_state::CoroStatus;
use crate::lifetime::local_handles::{
    admitted_actor, current_actor_role_root, current_handles, hew_actor_handle_release,
    hew_actor_handle_retain, mint_lookup, HewLocalPidId, PublicationAuthority,
};
use crate::node_identity::HewNodeId;
use crate::node_identity::NodeId;
use crate::util::MutexExt;

enum Visibility {
    Local,
    Cluster,
    Filter(Mutex<Filter>),
}

struct Filter(HewCallableValue);

// SAFETY: the compiler requires Send captures. A mutex serializes invocation,
// and the final owner releases the environment after the last invocation.
unsafe impl Send for Filter {}

impl Drop for Filter {
    fn drop(&mut self) {
        // SAFETY: the publication took the sole environment owner.
        unsafe { crate::callable::hew_callable_drop(&raw mut self.0) };
    }
}

#[repr(C)]
struct PeerInfo {
    id: HewNodeId,
    region: *mut HewString,
}

impl Drop for PeerInfo {
    fn drop(&mut self) {
        // SAFETY: the predicate only borrowed this managed region.
        unsafe { hew_cabi::string::string_release(self.region) };
    }
}

impl Filter {
    fn admits(&self, peer: HewNodeId, region: &str) -> Option<bool> {
        let mut info = PeerInfo {
            id: peer,
            // An enrolment without a region presents the empty string.
            region: hew_cabi::string::string_from_str(region),
        };
        let argument = (&raw mut info).cast();
        let mut accepted = false;
        // A predicate that polls has no synchronous entry on a target that
        // cannot park a turn's stack, so drive either kind to its end. A
        // failed invocation leaves its fault with `invocation`.
        let mut invocation = BorrowedInvocation::new();
        // SAFETY: this monomorphic descriptor lives as long as its carrier.
        // The checked predicate borrows one PeerInfo and returns bool. Both
        // slots and the root state outlive the drained invocation.
        let status = unsafe {
            with_root_invocation(|state, readiness| loop {
                let status = invocation.poll(
                    state,
                    &self.0,
                    &raw const argument,
                    (&raw mut accepted).cast(),
                );
                if status != CoroStatus::Pending {
                    return status as i32;
                }
                readiness.wait();
            })
        };
        (status == CoroStatus::Complete as i32).then_some(accepted)
    }
}

pub(super) struct Entry {
    pub(super) handle: HewLocalPidId,
    ty: Box<[u32]>,
    pub(super) contract: Option<Contract>,
    visibility: Visibility,
    pub(super) authority: PublicationAuthority,
}

impl Drop for Entry {
    fn drop(&mut self) {
        hew_actor_handle_release(self.handle);
    }
}

impl Entry {
    /// A repeat publication of the same binding keeps every lease in the
    /// index. Filter environments may differ even for the same actor.
    fn same_binding(&self, other: &Self) -> bool {
        self.handle == other.handle
            && self.ty == other.ty
            && matches!(
                (&self.visibility, &other.visibility),
                (Visibility::Local, Visibility::Local) | (Visibility::Cluster, Visibility::Cluster)
            )
    }

    fn advertised(&self) -> bool {
        matches!(self.visibility, Visibility::Cluster)
    }
}

/// The lease owns its generation even after the index moves to another actor.
pub struct HewPublication(Arc<Entry>);

#[derive(Default)]
pub(crate) struct LocalNames {
    index: Mutex<Index>,
}

#[derive(Default)]
struct Index {
    entries: FxHashMap<Box<str>, Vec<Arc<Entry>>>,
    /// Open leases whose name now points elsewhere. They keep their grants
    /// until they close or their actor retires.
    displaced: Vec<Arc<Entry>>,
}

impl LocalNames {
    fn current(&self, name: &str) -> Option<Arc<Entry>> {
        self.index
            .lock_or_recover()
            .entries
            .get(name)?
            .last()
            .cloned()
    }

    fn bind(&self, name: &str, entry: &Arc<Entry>) -> bool {
        let mut index = self.index.lock_or_recover();
        let Index { entries, displaced } = &mut *index;
        // Terminal withdrawal takes this same lock. A retiring actor cannot
        // acquire another name between withdrawal and releasing its identity.
        if !live(entry.handle) || !entry.authority.is_live() {
            return false;
        }
        let leases = entries.entry(name.into()).or_default();
        let advertised = leases
            .last()
            .filter(|old| old.advertised())
            .map(|old| old.handle);
        if leases.last().is_some_and(|old| !entry.same_binding(old)) {
            displaced.append(leases);
        }
        leases.push(Arc::clone(entry));
        let observer = if entry.advertised() {
            publish(name, entry.handle)
        } else if let Some(old) = advertised {
            withdraw(name, old)
        } else {
            None
        };
        drop(index);
        if let Some(observer) = observer {
            observer.notify();
        }
        true
    }

    fn close(&self, entry: &Entry) {
        let mut index = self.index.lock_or_recover();
        entry.authority.revoke();
        index.displaced.retain(|lease| lease.authority.is_live());
        // A lookup may itself have been published under another name. Remove
        // all dependent bindings, leaving independent duplicate leases live.
        let mut observers = Vec::new();
        index.entries.retain(|name, leases| {
            let advertised = leases
                .last()
                .filter(|current| current.advertised())
                .map(|current| current.handle);
            leases.retain(|lease| lease.authority.is_live());
            if let Some(target) = advertised.filter(|_| leases.is_empty()) {
                observers.extend(withdraw(name, target));
            }
            !leases.is_empty()
        });
        drop(index);
        reclaim_revoked_lookups();
        for observer in observers {
            observer.notify();
        }
    }
}

fn reclaim_revoked_lookups() {
    super::with_current_node_snapshot(|node| {
        let Some(node) = node else { return };
        if node.conn_mgr.is_null() {
            return;
        }
        // SAFETY: the read guard pins the node and its connection manager.
        unsafe { (*node.conn_mgr).service_exports.reclaim_revoked_lookups() };
    });
}

/// Use the same retirement test for the local index and discovery metadata.
/// A vacant role still belongs to its live supervisor.
pub(super) fn live(handle: HewLocalPidId) -> bool {
    use crate::internal::types::HewActorState;
    if handle.actor_address().is_some() {
        return crate::lifetime::live_actors::pin_actor(handle).is_some_and(|pin| {
            let state = pin
                .actor()
                .actor_state
                .load(std::sync::atomic::Ordering::Acquire);
            !matches!(state, value if value == HewActorState::Stopping as i32
                || value == HewActorState::Stopped as i32
                || value == HewActorState::Crashing as i32
                || value == HewActorState::Crashed as i32)
        });
    }
    current_actor_role_root(handle).is_some_and(crate::supervisor::actor_role_authority_live)
}

type Changed = Option<Arc<super::observation::NodeObservation>>;

/// The index serializes changes with startup and retirement. Under its lock
/// only mutate the registry and queue peer updates. Wake subscribers later.
fn publish(name: &str, handle: HewLocalPidId) -> Changed {
    let name = CString::new(name).ok()?;
    let location = super::service_api::local_actor_identity(handle)?;
    super::with_current_node_snapshot(|node| {
        let node = node?;
        if node.state.load(std::sync::atomic::Ordering::Acquire) != super::NODE_STATE_RUNNING
            || node.auth.node_identity() != Some(location.node())
            || node.auth.session_incarnation() != Some(location.incarnation())
        {
            return None;
        }
        // SAFETY: the node is pinned and the owned name remains live.
        unsafe { super::register_location(node, name.as_ptr(), location) }
    })
}

fn withdraw(name: &str, handle: HewLocalPidId) -> Changed {
    let name = CString::new(name).ok()?;
    let expected = super::service_api::local_actor_identity(handle)?;
    super::with_current_node_snapshot(|node| {
        let node = node?;
        if node.state.load(std::sync::atomic::Ordering::Acquire) != super::NODE_STATE_RUNNING {
            return None;
        }
        // SAFETY: the read guard pins the node and the name is a live C string.
        unsafe { super::remove_location(node, name.as_ptr(), expected) }
    })
}

/// The same visibility gate covers startup and a live publication.
pub(crate) fn publish_all() {
    let Some(handles) = current_handles() else {
        return;
    };
    let index = handles.names.index.lock_or_recover();
    let observers: Vec<_> = index
        .entries
        .iter()
        .filter_map(|(name, leases)| {
            let entry = leases.last()?;
            if entry.advertised() && entry.authority.is_live() {
                publish(name, entry.handle)
            } else {
                None
            }
        })
        .collect();
    drop(index);
    for observer in observers {
        observer.notify();
    }
}

fn retire(matches: impl Fn(HewLocalPidId) -> bool) {
    let Some(handles) = current_handles() else {
        return;
    };
    let mut index = handles.names.index.lock_or_recover();
    let mut revoked = false;
    index.displaced.retain(|entry| {
        let retired = matches(entry.handle);
        if retired {
            entry.authority.revoke();
            revoked = true;
        }
        !retired
    });
    index.entries.retain(|_, leases| {
        if leases.last().is_some_and(|entry| matches(entry.handle)) {
            for entry in leases {
                entry.authority.revoke();
            }
            revoked = true;
            false
        } else {
            true
        }
    });
    drop(index);
    if revoked {
        reclaim_revoked_lookups();
    }
}

pub(crate) fn retire_actor(handle: HewLocalPidId) {
    retire(|target| target == handle);
}

pub(crate) fn retire_role(root: HewLocalPidId) {
    retire(|target| current_actor_role_root(target) == Some(root));
}

/// Bind a local actor. The filter, when present, is consumed on all paths.
///
/// # Safety
/// The name, local slot array and wire contract are borrowed for this call. A filter transfers
/// one synchronous Send predicate. The caller supplies a fresh output slot.
#[no_mangle]
pub unsafe extern "C" fn hew_node_publish(
    name: *const HewString,
    handle: HewLocalPidId,
    ty: *const u32,
    ty_len: usize,
    data: *const u8,
    len: usize,
    visibility: c_int,
    filter: *mut HewCallableValue,
    out: *mut *mut HewPublication,
) -> c_int {
    crate::node_hooks::install();
    let visibility = match visibility {
        0 => Visibility::Local,
        1 => Visibility::Cluster,
        // SAFETY: the caller transfers the filter payload exactly once.
        2 if !filter.is_null() => Visibility::Filter(Mutex::new(Filter(unsafe { filter.read() }))),
        _ => return 1,
    };
    // SAFETY: the name is borrowed from the caller.
    let name = unsafe { string_as_str(name) };
    if name.is_empty()
        || name.contains('\0')
        || (matches!(visibility, Visibility::Cluster)
            && name.len() > crate::envelope::MAX_REGISTRY_GOSSIP_NAME_BYTES)
    {
        return 1;
    }
    let Some(handles) = current_handles() else {
        return 2;
    };
    let authority = PublicationAuthority::new(handle);
    let Some(handle) = admitted_actor(handle) else {
        return 2;
    };
    // SAFETY: the compiler supplies static type identity and contract bytes.
    let ty = unsafe { std::slice::from_raw_parts(ty, ty_len) }.into();
    let contract = if len == 0 {
        None
    } else {
        // SAFETY: the caller supplies the complete descriptor.
        Contract::decode(unsafe { std::slice::from_raw_parts(data, len) }).ok()
    };
    let entry = Arc::new(Entry {
        handle: hew_actor_handle_retain(handle),
        ty,
        contract,
        visibility,
        authority,
    });
    if !handles.names.bind(name, &entry) {
        return 2;
    }
    // SAFETY: the caller provides writable storage for this sole lease.
    unsafe { out.write(Box::into_raw(Box::new(HewPublication(entry)))) };
    0
}

/// Revoke this generation before returning, even if another replaced it.
///
/// # Safety
/// The caller transfers its unique live publication pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_publication_close(publication: *mut HewPublication) {
    if publication.is_null() {
        return;
    }
    // SAFETY: publication is an unconsumed lease returned by hew_node_publish.
    let lease = unsafe { Box::from_raw(publication) };
    if let Some(handles) = current_handles() {
        handles.names.close(&lease.0);
    } else {
        lease.0.authority.revoke();
    }
}

pub(super) fn current(name: &str) -> Option<Arc<Entry>> {
    current_handles()?.names.current(name)
}

impl Entry {
    pub(super) fn filtered(&self) -> bool {
        matches!(&self.visibility, Visibility::Filter(_))
    }

    pub(super) fn local(&self, ty: u32) -> Result<HewLocalPidId, AskError> {
        if !live(self.handle) || !self.authority.is_live() {
            return Err(AskError::StaleRef);
        }
        let grant = match self.ty.as_ref() {
            [actor, ..] if *actor == ty => self.authority.clone(),
            [_, interface, messages @ ..] if *interface == ty => self.authority.project(messages),
            _ => return Err(AskError::Refused),
        };
        self.authority
            .claim(|| mint_lookup(self.handle, grant))
            .flatten()
            .ok_or(AskError::StaleRef)
    }

    pub(super) fn admit(
        self: &Arc<Self>,
        manager: &crate::connection::HewConnMgr,
        name: String,
        peer: NodeId,
        region: Arc<str>,
        removed: Arc<AtomicBool>,
        complete: impl FnOnce(bool) + Send + 'static,
    ) {
        if !self.filtered() {
            return complete(self.advertised());
        }
        // SAFETY: the caller pins the manager and its observation hub.
        let Some(registry) = (unsafe { manager.registry.as_ref() }) else {
            return complete(false);
        };
        let entry = Arc::clone(self);
        manager.service_exports.admission.submit(
            registry.observer(),
            peer,
            name,
            removed,
            Box::new(move |begin| {
                let Visibility::Filter(filter) = &entry.visibility else {
                    return Some(false);
                };
                // Captures are Send. Only one evaluation may borrow them.
                let filter = filter.lock_or_recover();
                // The budget starts at the call, after the lock is held.
                if !entry.authority.is_live() || !begin() {
                    return Some(false);
                }
                filter.admits(peer.into(), &region)
            }),
            Box::new(complete),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::coro_state::{hew_coro_safepoint, hew_coro_state_finish, HewCoroState};
    use hew_cabi::callable::{HewCallableDescriptor, HewCallableInvoke};
    use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
    use std::ffi::c_void;
    use std::ptr;

    /// A loop compiled as a coroutine, the only form of a polling predicate on
    /// a target without parked stacks. It polls 100 times and admits, or polls
    /// until it is cancelled.
    unsafe extern "C" fn poll_loop<const BOUNDED: bool>(
        _: *mut c_void,
        _: *const *mut c_void,
        accepted: *mut c_void,
        fault: *mut *mut c_void,
        state: *mut c_void,
    ) -> *mut c_void {
        let state = state.cast::<HewCoroState>();
        // SAFETY: the driver lends a live state and writable result and fault
        // slots, and this body never suspends.
        unsafe {
            let mut polls = 0;
            while !BOUNDED || polls < 100 {
                polls += 1;
                match hew_coro_safepoint(state, 1) {
                    0 => {}
                    2 => {
                        let code = crate::coro_state::hew_coro_state_cancel_code(state);
                        fault.write(crate::fault::hew_fault_new(code).cast());
                        hew_coro_state_finish(state, code);
                        return ptr::null_mut();
                    }
                    other => panic!("a filter yielded its worker: {other}"),
                }
            }
            accepted.cast::<bool>().write(true);
            hew_coro_state_finish(state, 0);
        }
        ptr::null_mut()
    }

    const fn coroutine(invoke: HewCallableInvoke) -> HewCallableDescriptor {
        HewCallableDescriptor {
            environment: &HewValueLayout {
                size: 0,
                align: 1,
                ownership_kind: HewTypeOwnershipKind::Plain,
                release_flags: 0,
                clone_fn: None,
                drop_fn: None,
                release_start: None,
                code_owner: ptr::null(),
                managed: ptr::null(),
            },
            invoke_borrow: Some(invoke),
            invoke_once: None,
            invoke_borrow_sync: None,
            invoke_once_sync: None,
            specializations: ptr::null(),
        }
    }
    const BOUNDED: &HewCallableDescriptor = &coroutine(poll_loop::<true>);
    const ENDLESS: &HewCallableDescriptor = &coroutine(poll_loop::<false>);

    fn evaluate(descriptor: &'static HewCallableDescriptor) -> (bool, Vec<&'static str>) {
        let _runtime = crate::runtime_test_guard();
        let filter = Filter(HewCallableValue {
            environment: ptr::null_mut(),
            descriptor,
        });
        let peer = NodeId::from_bytes([7; 16]);
        let pool = super::super::admission::Pool::new(
            std::time::Duration::from_millis(40),
            std::time::Duration::from_mins(10),
        );
        let observer = Arc::default();
        let (sender, verdict) = std::sync::mpsc::channel();
        pool.submit(
            Arc::clone(&observer),
            peer,
            "looping".into(),
            Arc::default(),
            Box::new(move |begin| {
                assert!(begin());
                filter.admits(peer.into(), "eu")
            }),
            Box::new(move |admitted| sender.send(admitted).unwrap()),
        );
        let admitted = verdict.recv().unwrap();
        (admitted, observer.filter_reasons_for_test())
    }

    /// Counterfactual: a predicate with no synchronous entry was never called
    /// and every lookup was denied as a trap.
    #[test]
    fn a_predicate_compiled_as_a_coroutine_runs_to_its_verdict() {
        assert_eq!(evaluate(BOUNDED), (true, vec![]));
    }

    #[test]
    fn a_coroutine_predicate_that_never_returns_ends_at_its_budget() {
        assert_eq!(evaluate(ENDLESS), (false, vec!["budget"]));
    }
}
