//! A node can accept both local and network peers under one identity.
//! Each carrier keeps its own bounded slot table. The manager sees disjoint
//! handles and owns admission, reconnection, shutdown and TLS for both.

use crate::transport::{self, HewTransport, HewTransportOps, HEW_CONN_INVALID, MAX_CONNS};
use std::ffi::{c_char, c_int, c_void, CStr};
use std::sync::atomic::{AtomicBool, Ordering};

#[expect(
    clippy::cast_possible_truncation,
    clippy::cast_possible_wrap,
    reason = "the bounded transport slots fit in c_int"
)]
const LOCAL: c_int = MAX_CONNS as c_int;
pub(crate) const DIRECT_SLOTS: usize = MAX_CONNS * 2;

struct Listeners {
    network: *mut HewTransport,
    local: *mut HewTransport,
    local_first: AtomicBool,
}

impl Drop for Listeners {
    fn drop(&mut self) {
        // SAFETY: this wrapper takes sole ownership after both binds succeed.
        unsafe {
            super::free_transport(self.local);
            super::free_transport(self.network);
        }
    }
}

/// Add a local listener to a live, unpublished network transport. On failure
/// the caller still owns the network transport.
pub(super) unsafe fn pair(network: *mut HewTransport, path: &CStr) -> Option<*mut HewTransport> {
    // SAFETY: a successful constructor gives us exclusive ownership.
    let local = unsafe { transport::hew_transport_unix_new() };
    // SAFETY: a non-null handle has its constructor's static vtable.
    let t = unsafe { local.as_ref() }?;
    // SAFETY: the local transport is unpublished and path is a valid C string.
    if !unsafe { (*t.ops).listen }.is_some_and(|listen| {
        // SAFETY: this is the listener's own implementation and live path.
        unsafe { listen(t.r#impl, path.as_ptr()) == 0 }
    }) {
        // SAFETY: unpublished, owned by this function.
        unsafe { super::free_transport(local) };
        return None;
    }
    let listeners = Box::new(Listeners {
        network,
        local,
        local_first: AtomicBool::new(true),
    });
    Some(Box::into_raw(Box::new(HewTransport {
        ops: &raw const OPS,
        r#impl: Box::into_raw(listeners).cast(),
    })))
}

unsafe fn listeners<'a>(ptr: *mut c_void) -> &'a Listeners {
    // SAFETY: only the private OPS table passes its pinned implementation.
    unsafe { &*ptr.cast::<Listeners>() }
}

impl Listeners {
    fn split(&self, id: c_int) -> (*mut HewTransport, c_int) {
        if id >= LOCAL {
            (self.local, id - LOCAL)
        } else {
            (self.network, id)
        }
    }
}

/// Resolve a manager handle for operations that inspect carrier-specific state.
/// The caller must keep the outer transport alive for the entire operation.
pub(crate) unsafe fn carrier(t: *mut HewTransport, id: c_int) -> (*mut HewTransport, c_int) {
    // SAFETY: caller pins the outer transport. Only this module installs OPS.
    unsafe {
        if !t.is_null() && std::ptr::eq((*t).ops, &raw const OPS) {
            return listeners((*t).r#impl).split(id);
        }
    }
    (t, id)
}

pub(crate) unsafe fn cancel(t: *mut HewTransport) {
    // SAFETY: manager pins the listeners and their slot tables until all workers exit.
    unsafe {
        let (network, _) = carrier(t, 0);
        if network != t {
            transport::hew_transport_cancel_io(carrier(t, LOCAL).0);
        }
        transport::hew_transport_cancel_io(network);
    }
}

fn handle(id: c_int, local: bool) -> c_int {
    if id < 0 {
        HEW_CONN_INVALID
    } else if local {
        id + LOCAL
    } else {
        id
    }
}

unsafe extern "C" fn connect(ptr: *mut c_void, address: *const c_char) -> c_int {
    // SAFETY: manager pins the wrapper and the target CString through connect.
    unsafe {
        let pair = listeners(ptr);
        let local = CStr::from_ptr(address).to_bytes().starts_with(b"unix:");
        let t = &*if local { pair.local } else { pair.network };
        (*t.ops).connect.map_or(HEW_CONN_INVALID, |dial| {
            handle(dial(t.r#impl, address), local)
        })
    }
}

unsafe extern "C" fn accept(ptr: *mut c_void, timeout: c_int) -> c_int {
    // SAFETY: the single node accept loop pins both listeners until it joins.
    let pair = unsafe { listeners(ptr) };
    let first = pair.local_first.fetch_xor(true, Ordering::Relaxed);
    // Probe the preferred listener first, then wait briefly on the other.
    // Alternate priority even under a continuous backlog on one carrier.
    for (local, wait) in [(first, 0), (!first, timeout.clamp(0, 5))] {
        // SAFETY: only the matching child implementation is given to its ops.
        unsafe {
            let t = &*if local { pair.local } else { pair.network };
            if let Some(next) = (*t.ops).accept {
                let id = next(t.r#impl, wait);
                if id >= 0 {
                    return handle(id, local);
                }
            }
        }
    }
    HEW_CONN_INVALID
}

unsafe extern "C" fn close(ptr: *mut c_void, id: c_int) {
    // SAFETY: the manager owns this slot until close completes.
    unsafe {
        let (t, slot) = listeners(ptr).split(id);
        if let Some(close) = (*(*t).ops).close_conn {
            close((*t).r#impl, slot);
        }
    }
}

unsafe extern "C" fn destroy(ptr: *mut c_void) {
    // SAFETY: the node joined its workers and returned the allocation from pair.
    unsafe { drop(Box::from_raw(ptr.cast::<Listeners>())) };
}

// Both listeners are already bound. Data operations go through the authenticated
// channel's physical carrier. A raw send on the wrapper must never bypass TLS.
static OPS: HewTransportOps = HewTransportOps {
    listen: None,
    accept: Some(accept),
    connect: Some(connect),
    send: None,
    recv: None,
    close_conn: Some(close),
    destroy: Some(destroy),
};
