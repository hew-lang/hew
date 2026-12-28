//! Framed byte queues owned by one relay circuit and its connection leases.

use std::collections::VecDeque;
use std::ffi::{c_int, c_void};
use std::sync::{Arc, Condvar, Mutex, MutexGuard};

use crate::node_protocol_generated as wire;
use crate::transport::{
    connection_attempt_remaining, HewTransport, HewTransportOps, MAX_FRAME_SIZE,
};
use crate::util::MutexExt;

use super::{carrier_frame, close_circuit, Circuit, SendConnMgr, CHUNK_BYTES};
use crate::connection::ConnectionTransport;

use crate::connection::channel::stream_tls::{ByteStream, Evidence, Tls};

#[derive(Debug, Default)]
struct Incoming {
    chunks: VecDeque<Vec<u8>>,
    front_offset: usize,
    available: usize,
    wire_offset: u64,
    closed: bool,
}

#[derive(Debug, Default)]
pub(in crate::connection) struct Endpoint {
    incoming: Mutex<Incoming>,
    changed: Condvar,
    send_offset: Mutex<u64>,
}

impl Endpoint {
    pub(super) fn push(&self, offset: u64, body: Vec<u8>) -> bool {
        let mut incoming = self.incoming.lock_or_recover();
        let Some(end) = offset.checked_add(u64::try_from(body.len()).unwrap_or(u64::MAX)) else {
            return false;
        };
        if incoming.closed
            || incoming.wire_offset != offset
            || incoming.available.saturating_add(body.len()) > MAX_FRAME_SIZE + 4
        {
            return false;
        }
        incoming.wire_offset = end;
        incoming.available += body.len();
        incoming.chunks.push_back(body);
        self.changed.notify_all();
        true
    }

    pub(in crate::connection) fn close(&self) {
        let mut incoming = self.incoming.lock_or_recover();
        incoming.closed = true;
        incoming.chunks.clear();
        incoming.available = 0;
        self.changed.notify_all();
    }

    fn read_exact<'a>(
        &'a self,
        mut incoming: MutexGuard<'a, Incoming>,
        output: &mut [u8],
    ) -> Option<MutexGuard<'a, Incoming>> {
        let mut written = 0;
        while written < output.len() {
            if incoming.closed {
                return None;
            }
            if let Some(chunk) = incoming.chunks.pop_front() {
                let start = incoming.front_offset;
                let count = (chunk.len() - start).min(output.len() - written);
                output[written..written + count].copy_from_slice(&chunk[start..start + count]);
                incoming.available -= count;
                written += count;
                if start + count == chunk.len() {
                    incoming.front_offset = 0;
                } else {
                    incoming.front_offset += count;
                    incoming.chunks.push_front(chunk);
                }
                continue;
            }
            incoming = if let Some(remaining) = connection_attempt_remaining() {
                if remaining.is_zero() {
                    return None;
                }
                let (guard, timeout) = self
                    .changed
                    .wait_timeout(incoming, remaining)
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if timeout.timed_out() {
                    return None;
                }
                guard
            } else {
                self.changed
                    .wait(incoming)
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
            };
        }
        Some(incoming)
    }
}

struct Driver {
    manager: SendConnMgr,
    circuit: Arc<Circuit>,
    tls: Tls,
}

pub(super) fn connection(
    manager: *mut crate::connection::HewConnMgr,
    circuit: Arc<Circuit>,
    initiator: bool,
) -> Option<ConnectionTransport> {
    // SAFETY: the tracked admission worker pins the manager through this call.
    let manager_ref = unsafe { &*manager };
    let Some(tls) = Tls::new(&manager_ref.auth, initiator) else {
        close_circuit(manager_ref, &circuit, None);
        return None;
    };
    let driver = Box::new(Driver {
        manager: SendConnMgr(manager),
        circuit,
        tls,
    });
    if !driver.tls.handshake(&*driver) {
        close_circuit(manager_ref, &driver.circuit, None);
        return None;
    }
    Some(ConnectionTransport::owned(HewTransport {
        ops: &raw const OPS,
        r#impl: Box::into_raw(driver).cast(),
    }))
}

impl ByteStream for Driver {
    fn read_exact(&self, output: &mut [u8]) -> bool {
        let Some(endpoint) = &self.circuit.endpoint else {
            return false;
        };
        endpoint
            .read_exact(endpoint.incoming.lock_or_recover(), output)
            .is_some()
    }

    fn write_all(&self, bytes: &[u8]) -> bool {
        send_raw(self, bytes) >= 0
    }
}

unsafe extern "C" fn send(
    opaque: *mut c_void,
    conn: c_int,
    data: *const c_void,
    length: usize,
) -> c_int {
    // SAFETY: the owning transport lease pins its driver throughout this call.
    let Some(driver) = (unsafe { opaque.cast::<Driver>().as_ref() }) else {
        return -1;
    };
    if data.is_null() || conn != driver.circuit.conn_id || length > MAX_FRAME_SIZE {
        return -1;
    }
    // SAFETY: the transport contract supplies the advertised readable payload.
    let data = unsafe { std::slice::from_raw_parts(data.cast::<u8>(), length) };
    if driver.tls.send(driver, data) {
        c_int::try_from(length).unwrap_or(-1)
    } else {
        -1
    }
}

fn send_raw(driver: &Driver, data: &[u8]) -> c_int {
    let Some(endpoint) = &driver.circuit.endpoint else {
        return -1;
    };
    // SAFETY: the connection/worker lease pins the manager until this driver drops.
    let manager = unsafe { &*driver.manager.0 };
    let mut offset = endpoint.send_offset.lock_or_recover();
    for chunk in data.chunks(CHUNK_BYTES) {
        if driver
            .circuit
            .closed
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return -1;
        }
        let Some(next) = offset.checked_add(u64::try_from(chunk.len()).unwrap_or(u64::MAX)) else {
            close_circuit(manager, &driver.circuit, None);
            return -1;
        };
        let payload = wire::RelayChunk {
            circuit: driver.circuit.left.id,
            offset: *offset,
            body: chunk.to_vec(),
        }
        .encode(hew_codec::Format::Cbor);
        if !carrier_frame(
            manager,
            driver.circuit.left,
            crate::envelope::CTRL_RELAY_CHUNK,
            payload,
        )
        .is_some_and(|(claim, frame)| claim.send_and_wait(frame))
        {
            close_circuit(manager, &driver.circuit, None);
            return -1;
        }
        *offset = next;
    }
    c_int::try_from(data.len()).unwrap_or(-1)
}

unsafe extern "C" fn recv(
    opaque: *mut c_void,
    conn: c_int,
    data: *mut c_void,
    capacity: usize,
) -> c_int {
    // SAFETY: the owning transport lease pins its driver throughout this call.
    let Some(driver) = (unsafe { opaque.cast::<Driver>().as_ref() }) else {
        return -1;
    };
    if data.is_null() || conn != driver.circuit.conn_id {
        return -1;
    }
    // SAFETY: the transport contract supplies the advertised writable buffer.
    let output = unsafe { std::slice::from_raw_parts_mut(data.cast::<u8>(), capacity) };
    if let Some(length) = driver.tls.recv(driver, output) {
        return c_int::try_from(length).unwrap_or(-1);
    }
    // SAFETY: the reader/worker owns its manager lease until this driver drops.
    close_circuit(unsafe { &*driver.manager.0 }, &driver.circuit, None);
    -1
}

unsafe extern "C" fn close(opaque: *mut c_void, conn: c_int) {
    // SAFETY: the owning transport lease pins its driver throughout this call.
    let Some(driver) = (unsafe { opaque.cast::<Driver>().as_ref() }) else {
        return;
    };
    if conn == driver.circuit.conn_id {
        // SAFETY: the connection/worker lease pins the manager.
        close_circuit(unsafe { &*driver.manager.0 }, &driver.circuit, None);
    }
}

unsafe extern "C" fn destroy(opaque: *mut c_void) {
    if opaque.is_null() {
        return;
    }
    // SAFETY: the last transport owner transfers this one driver allocation.
    let driver = unsafe { Box::from_raw(opaque.cast::<Driver>()) };
    // SAFETY: transport owners drop before their reader/send/worker manager leases.
    close_circuit(unsafe { &*driver.manager.0 }, &driver.circuit, None);
}

static OPS: HewTransportOps = HewTransportOps {
    connect: None,
    listen: None,
    accept: None,
    send: Some(send),
    recv: Some(recv),
    close_conn: Some(close),
    destroy: Some(destroy),
};

/// # Safety
/// The caller pins the transport and its driver throughout admission.
pub(in crate::connection) unsafe fn evidence(
    transport: *const HewTransport,
    conn: c_int,
) -> Option<(Arc<Endpoint>, Evidence)> {
    // SAFETY: caller pins a live transport or supplies null.
    let transport = unsafe { transport.as_ref() }?;
    if !std::ptr::eq(transport.ops, &raw const OPS) {
        return None;
    }
    // SAFETY: exact ops identity establishes this private driver type.
    let driver = unsafe { transport.r#impl.cast::<Driver>().as_ref() }?;
    if conn != driver.circuit.conn_id {
        return None;
    }
    Some((driver.circuit.endpoint.clone()?, driver.tls.evidence()?))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn relay_rejects_duplicate_offsets_and_excessive_buffering() {
        let endpoint = Endpoint::default();
        assert!(!endpoint.push(0, vec![0; MAX_FRAME_SIZE + 5]));
        assert!(endpoint.push(0, b"ab".to_vec()));
        assert!(!endpoint.push(0, b"cd".to_vec()));
        assert!(endpoint.push(2, b"cd".to_vec()));
        let mut buf = [0; 4];
        assert!(endpoint
            .read_exact(endpoint.incoming.lock_or_recover(), &mut buf)
            .is_some());
        assert_eq!(&buf, b"abcd");
    }

    #[test]
    fn carrier_retirement_wakes_its_reader_and_cannot_close_a_replacement() {
        use crate::connection::relay::{Carrier, CircuitKey};
        let mut transport = HewTransport {
            ops: std::ptr::null(),
            r#impl: std::ptr::null_mut(),
        };
        // SAFETY: this test pins transport and manager until both readers join.
        unsafe {
            let manager = crate::connection::hew_connmgr_new(
                &raw mut transport,
                None,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                1,
            );
            let owner = &*manager;
            let carrier = Carrier {
                conn: 7,
                publication: 1,
            };
            let circuit = owner
                .relay
                .install(CircuitKey { carrier, id: 1 }, None, &[])
                .unwrap();
            let reading = Arc::clone(&circuit);
            let started = Arc::new(std::sync::Barrier::new(2));
            let reader_started = Arc::clone(&started);
            let worker = std::thread::spawn(move || {
                reader_started.wait();
                let endpoint = reading.endpoint.as_ref().unwrap();
                endpoint
                    .read_exact(endpoint.incoming.lock_or_recover(), &mut [0; 16])
                    .is_some()
            });
            started.wait();
            super::super::carrier_lost(owner, 7, 1);
            assert!(!worker.join().unwrap());
            assert!(circuit.closed.load(std::sync::atomic::Ordering::Acquire));
            let successor = owner
                .relay
                .install(
                    CircuitKey {
                        carrier: Carrier {
                            conn: 7,
                            publication: 2,
                        },
                        id: 1,
                    },
                    None,
                    &[],
                )
                .unwrap();
            super::super::carrier_lost(owner, 7, 1);
            let endpoint = successor.endpoint.as_ref().unwrap();
            let bytes = b"live".to_vec();
            assert!(endpoint.push(0, bytes));
            let mut output = [0; 4];
            assert!(endpoint
                .read_exact(endpoint.incoming.lock_or_recover(), &mut output)
                .is_some());
            assert_eq!(&output, b"live");
            crate::connection::hew_connmgr_free(manager);
            assert!(endpoint
                .read_exact(endpoint.incoming.lock_or_recover(), &mut output)
                .is_none());
        }
    }

    #[test]
    fn relay_evidence_null_impl_returns_none() {
        let null_impl = Box::into_raw(Box::new(HewTransport {
            ops: &raw const OPS,
            r#impl: std::ptr::null_mut(),
        }));
        // SAFETY: `null_impl` is a boxed `HewTransport` with `OPS` and null `r#impl`.
        unsafe {
            assert!(evidence(null_impl, 1).is_none());
            let _ = Box::from_raw(null_impl);
        }
    }
}
