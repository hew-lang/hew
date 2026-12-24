//! Route URI dials, reconnects and accepts through one node identity.
//! The child index stays fixed while the manager owns any connection.

use crate::endpoints;
use crate::peer_binding::{PeerAuthSnapshot, TransportSelection as Kind};
use crate::transport::{self, HewTransport, HewTransportOps, HEW_CONN_INVALID, MAX_CONNS};
use crate::util::MutexExt;
use std::ffi::{c_char, c_int, c_void, CStr, CString};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, OnceLock};

// Bit 30 separates relay handles from every direct endpoint's slot range.
pub(crate) const DIRECT_SLOTS: usize = 1 << 30;

struct OwnedTransport(*mut HewTransport);

impl Drop for OwnedTransport {
    fn drop(&mut self) {
        // SAFETY: the wrapper owns this child until the manager has joined all
        // workers, or until an unpublished startup transaction rolls back.
        unsafe { super::free_transport(self.0) };
    }
}

struct Driver {
    kind: Kind,
    opening: Mutex<()>,
    transport: OnceLock<OwnedTransport>,
}

impl Driver {
    fn new(kind: Kind) -> Self {
        Self {
            kind,
            opening: Mutex::new(()),
            transport: OnceLock::new(),
        }
    }

    fn get(&self) -> Option<*mut HewTransport> {
        self.transport.get().map(|t| t.0)
    }

    fn open(&self, auth: &PeerAuthSnapshot) -> Option<*mut HewTransport> {
        if let Some(transport) = self.get() {
            return Some(transport);
        }
        // Several seed workers can start together. Construct only one driver
        // (including its QUIC runtime) and leave failed opens retryable.
        let _opening = self.opening.lock_or_recover();
        if let Some(transport) = self.get() {
            return Some(transport);
        }
        // SAFETY: the factory returns a fresh owned transport, or null.
        let t = unsafe { endpoints::create(self.kind, auth) };
        if t.is_null() {
            return None;
        }
        let _ = self.transport.set(OwnedTransport(t));
        self.get()
    }
}

struct Listeners {
    // Bound endpoints come first. Each permitted but unbound transport
    // gets a lazy outbound driver, with no listening socket or accept loop.
    drivers: Vec<Driver>,
    bound: usize,
    cursor: AtomicUsize,
    auth: PeerAuthSnapshot,
}

/// Identify an injected native transport by its own operations before
/// checking policy. Mesh transports need their node credentials before bind.
pub(super) unsafe fn configure(t: *mut HewTransport, auth: &PeerAuthSnapshot) -> Option<Kind> {
    // SAFETY: the caller exclusively owns this stopped transport. Each
    // driver checks its operations table before accessing the implementation.
    unsafe {
        if transport::hew_transport_is_tcp(t) {
            return Some(Kind::Tcp);
        }
        if transport::hew_transport_is_unix(t) {
            return Some(Kind::Unix);
        }
        #[cfg(feature = "quic")]
        if (transport::mesh_driver()?.install)(t, auth) == 0 {
            return Some(Kind::QuicMesh);
        }
    }
    #[cfg(not(feature = "quic"))]
    let _ = auth;
    None
}

pub(super) fn bind(
    addresses: &[(Kind, CString)],
    allowed: u8,
    auth: &PeerAuthSnapshot,
) -> Result<*mut HewTransport, String> {
    let mut drivers = Vec::new();
    for &(kind, ref address) in addresses {
        let scheme = endpoints::scheme(kind);
        let display = address.to_string_lossy();
        if endpoints::bit(kind) & allowed == 0 {
            return Err(format!(
                "transport '{scheme}' is disabled for listener '{scheme}://{display}'"
            ));
        }
        let child = Driver::new(kind);
        // SAFETY: the child is exclusively owned and its operations are static.
        let t = unsafe {
            &*child.open(auth).ok_or_else(|| {
                format!(
                    "failed to initialize '{scheme}' transport driver for '{scheme}://{display}'"
                )
            })?
        };
        // SAFETY: the transport was created by its own factory.
        let listen = unsafe { (*t.ops).listen }
            .ok_or_else(|| format!("transport '{scheme}' does not support listening"))?;
        let _ = crate::stream_error::take_last_error();
        // SAFETY: the caller retains this address throughout startup.
        if unsafe { listen(t.r#impl, address.as_ptr()) } != 0 {
            let cause = crate::stream_error::take_last_error();
            return Err(match cause {
                Some(detail) => format!("failed to bind {scheme} listener '{display}': {detail}"),
                None => format!("failed to bind {scheme} listener '{display}'"),
            });
        }
        drivers.push(child);
    }
    for kind in [Kind::Unix, Kind::Tcp, Kind::QuicMesh] {
        if endpoints::bit(kind) & allowed != 0 && !drivers.iter().any(|d| d.kind == kind) {
            drivers.push(Driver::new(kind));
        }
    }
    if drivers.is_empty() || drivers.len() > DIRECT_SLOTS / MAX_CONNS {
        return Err("no permitted listener or outbound transport drivers available".into());
    }
    let listeners = Box::new(Listeners {
        drivers,
        bound: addresses.len(),
        cursor: AtomicUsize::new(0),
        auth: auth.clone(),
    });
    Ok(Box::into_raw(Box::new(HewTransport {
        ops: &raw const OPS,
        r#impl: Box::into_raw(listeners).cast(),
    })))
}

unsafe fn listeners<'a>(ptr: *mut c_void) -> &'a Listeners {
    // SAFETY: only the private OPS table passes its pinned implementation.
    unsafe { &*ptr.cast::<Listeners>() }
}

unsafe fn wrapper<'a>(t: *mut HewTransport) -> Option<&'a Listeners> {
    // SAFETY: the caller pins the handle and its operations table.
    let t = unsafe { t.as_ref() }?;
    // SAFETY: only this wrapper uses the private OPS table.
    std::ptr::eq(t.ops, &raw const OPS).then(|| unsafe { listeners(t.r#impl) })
}

impl Listeners {
    fn split(&self, id: c_int) -> Option<(*mut HewTransport, c_int)> {
        let id = usize::try_from(id).ok()?;
        let t = self.drivers.get(id / MAX_CONNS)?.get()?;
        Some((t, c_int::try_from(id % MAX_CONNS).ok()?))
    }
}

/// The active wrapper freezes policy at startup for all subsequent dials.
pub(super) unsafe fn supports(t: *mut HewTransport, kind: Kind) -> bool {
    // SAFETY: the caller pins the active node and transport.
    unsafe { wrapper(t) }.is_some_and(|set| set.drivers.iter().any(|d| d.kind == kind))
}

/// Resolve a manager handle for operations that inspect carrier-specific state.
/// The caller must keep the outer transport alive for the entire operation.
pub(crate) unsafe fn carrier(t: *mut HewTransport, id: c_int) -> (*mut HewTransport, c_int) {
    // SAFETY: caller pins the outer transport for the complete operation.
    if let Some(set) = unsafe { wrapper(t) } {
        return set.split(id).unwrap_or((t, HEW_CONN_INVALID));
    }
    (t, id)
}

/// The first bound IP endpoint supplies the test fixture's published port.
pub(super) unsafe fn first_ip(t: *mut HewTransport) -> *mut HewTransport {
    // SAFETY: the active node read guard pins the transport.
    let Some(set) = (unsafe { wrapper(t) }) else {
        return t;
    };
    set.drivers[..set.bound]
        .iter()
        .find(|d| d.kind != Kind::Unix)
        .and_then(Driver::get)
        .unwrap_or(std::ptr::null_mut())
}

pub(crate) unsafe fn cancel(t: *mut HewTransport) {
    // SAFETY: manager pins the drivers and their slot tables until all workers exit.
    unsafe {
        if let Some(set) = wrapper(t) {
            for child in set.drivers.iter().filter_map(Driver::get) {
                transport::hew_transport_cancel_io(child);
            }
        } else {
            transport::hew_transport_cancel_io(t);
        }
    }
}

fn handle(index: usize, id: c_int) -> c_int {
    usize::try_from(id)
        .ok()
        .filter(|&slot| slot < MAX_CONNS)
        .and_then(|slot| c_int::try_from(index * MAX_CONNS + slot).ok())
        .unwrap_or(HEW_CONN_INVALID)
}

unsafe extern "C" fn connect(ptr: *mut c_void, address: *const c_char) -> c_int {
    // SAFETY: manager pins the wrapper and the target CString through connect.
    let set = unsafe { listeners(ptr) };
    // SAFETY: the address is the manager's concrete URI, including on redial.
    let uri = unsafe { CStr::from_ptr(address) };
    let Some((kind, raw)) = uri
        .to_str()
        .ok()
        .and_then(|uri| endpoints::parse(uri, false))
    else {
        return HEW_CONN_INVALID;
    };
    let Some((index, driver)) = set.drivers.iter().enumerate().find(|(_, d)| d.kind == kind) else {
        return HEW_CONN_INVALID;
    };
    let Some(child) = driver.open(&set.auth) else {
        return HEW_CONN_INVALID;
    };
    let Ok(raw) = CString::new(raw) else {
        return HEW_CONN_INVALID;
    };
    // SAFETY: the child and raw address outlive this synchronous driver call.
    unsafe {
        let t = &*child;
        (*t.ops).connect.map_or(HEW_CONN_INVALID, |dial| {
            handle(index, dial(t.r#impl, raw.as_ptr()))
        })
    }
}

unsafe extern "C" fn accept(ptr: *mut c_void, timeout: c_int) -> c_int {
    // SAFETY: the single node accept loop pins all drivers until joined.
    let set = unsafe { listeners(ptr) };
    if set.bound == 0 {
        return HEW_CONN_INVALID;
    }
    let first = set.cursor.fetch_add(1, Ordering::Relaxed) % set.bound;
    // Rotate priority even under continuous backlog. Only the final poll
    // waits, keeping shutdown latency independent of the number of listeners.
    // A lone listener can wait longer, since no other has to be looked at.
    let longest = if set.bound == 1 { 50 } else { 5 };
    for offset in 0..set.bound {
        let index = (first + offset) % set.bound;
        let wait = if offset + 1 == set.bound {
            timeout.clamp(0, longest)
        } else {
            0
        };
        let Some(child) = set.drivers[index].get() else {
            continue;
        };
        // SAFETY: only the matching child implementation is given to its ops.
        unsafe {
            let t = &*child;
            if let Some(next) = (*t.ops).accept {
                let id = next(t.r#impl, wait);
                if id >= 0 {
                    return handle(index, id);
                }
            }
        }
    }
    HEW_CONN_INVALID
}

unsafe extern "C" fn close(ptr: *mut c_void, id: c_int) {
    // SAFETY: the manager owns this slot until close completes.
    unsafe {
        if let Some((t, slot)) = listeners(ptr).split(id) {
            if let Some(close) = (*(*t).ops).close_conn {
                close((*t).r#impl, slot);
            }
        }
    }
}

unsafe extern "C" fn destroy(ptr: *mut c_void) {
    // SAFETY: the node joined its workers and returned the allocation from bind.
    unsafe { drop(Box::from_raw(ptr.cast::<Listeners>())) };
}

// Data operations go through the authenticated channel's physical carrier.
// A raw send on the wrapper must never bypass TLS.
static OPS: HewTransportOps = HewTransportOps {
    listen: None,
    accept: Some(accept),
    connect: Some(connect),
    send: None,
    recv: None,
    close_conn: Some(close),
    destroy: Some(destroy),
};
