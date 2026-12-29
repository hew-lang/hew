//! Admission over TLS-protected Unix sockets, TCP, QUIC streams and end-to-end relays.
use std::ffi::c_int;
use std::fmt;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use crate::peer_binding::{ConnectionOrigin, PeerAuthSnapshot};
use crate::transport::{HewTransport, NodeSocket, MAX_FRAME_SIZE};
use crate::util::MutexExt;
use crate::workload::PeerLease;

#[path = "stream_tls.rs"]
pub(super) mod stream_tls;
use stream_tls::{ByteStream, Evidence, Tls};

impl ByteStream for NodeSocket {
    fn read_exact(&self, output: &mut [u8]) -> bool {
        self.read_exact(output)
    }
    fn write_all(&self, bytes: &[u8]) -> bool {
        self.write_all(bytes)
    }
}

/// Each stream socket owns its TLS engine here. QUIC and relay endpoints own theirs.
enum Carriage {
    Stream(Box<(NodeSocket, Tls)>),
    #[cfg(feature = "quic")]
    Quic(Box<dyn Fn() + Send + Sync>),
    Relay(Arc<super::relay::transport::Endpoint>),
    /// A script stands in for the peer. Unless it is `queued`, its frames are
    /// written by whoever sends them.
    #[cfg(any(test, feature = "fuzzing"))]
    Test {
        queued: bool,
    },
}

pub(super) struct ChannelProtection {
    carriage: Carriage,
    workload: Option<PeerLease>,
    /// Serialize writers without blocking the reader on a backpressured send.
    writer: Mutex<()>,
    faulted: AtomicBool,
    pub(super) outbox: super::outbox::Outbox,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ChannelRefusal {
    UnprotectedTransport,
    Handshake,
    Workload,
}

impl fmt::Display for ChannelRefusal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::UnprotectedTransport => "transport has no authenticated node channel",
            Self::Handshake => "hybrid TLS 1.3 node authentication failed",
            Self::Workload => "workload identity refused",
        })
    }
}

impl std::error::Error for ChannelRefusal {}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ChannelError {
    Preparation,
    FrameTooLarge { len: usize, max: usize },
    Faulted,
    Transport,
}

impl fmt::Display for ChannelError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::FrameTooLarge { len, max } => write!(
                f,
                "frame of {len} bytes exceeds the {max} byte channel limit"
            ),
            Self::Preparation => f.write_str("frame preparation declined"),
            Self::Faulted => f.write_str("authenticated channel is no longer usable"),
            Self::Transport => f.write_str("transport did not accept the whole frame"),
        }
    }
}

impl std::error::Error for ChannelError {}

impl ChannelProtection {
    #[cfg(any(test, feature = "fuzzing"))]
    pub(super) fn test_transport() -> Self {
        Self {
            carriage: Carriage::Test { queued: false },
            workload: None,
            writer: Mutex::new(()),
            faulted: AtomicBool::new(false),
            outbox: super::outbox::Outbox::default(),
        }
    }

    /// A scripted peer whose frames go through the queue as a real one's do.
    #[cfg(test)]
    pub(super) fn queued_test_transport() -> Self {
        Self {
            carriage: Carriage::Test { queued: true },
            ..Self::test_transport()
        }
    }

    /// Whether senders write to this connection's script themselves, and so
    /// see the effect at once.
    #[cfg(any(test, feature = "fuzzing"))]
    pub(super) fn scripted(&self) -> bool {
        matches!(self.carriage, Carriage::Test { queued: false })
    }

    pub(super) fn valid(&self) -> bool {
        if self.workload.as_ref().is_some_and(|peer| !peer.valid()) {
            self.interrupt();
        }
        !self.faulted.load(Ordering::Acquire)
    }

    /// Use handles acquired at admission. The reader owns manager cleanup,
    /// including reconnection, once the blocked receive returns.
    pub(super) fn interrupt(&self) {
        if self.faulted.swap(true, Ordering::AcqRel) {
            return;
        }
        match &self.carriage {
            Carriage::Stream(stream) => stream.0.interrupt(),
            #[cfg(feature = "quic")]
            Carriage::Quic(interrupt) => interrupt(),
            Carriage::Relay(endpoint) => endpoint.close(),
            #[cfg(any(test, feature = "fuzzing"))]
            Carriage::Test { .. } => {}
        }
    }

    #[cfg(test)]
    unsafe fn send(
        &self,
        transport: *mut HewTransport,
        conn_id: c_int,
        frame: &[u8],
    ) -> Result<(), ChannelError> {
        // SAFETY: the test caller owns the complete transport and frame.
        unsafe { self.send_prepared(transport, conn_id, || Some(frame)) }
    }

    /// # Safety
    /// The caller holds the connection lease for the full operation.
    pub(super) unsafe fn send_prepared<B: AsRef<[u8]>>(
        &self,
        transport: *mut HewTransport,
        conn_id: c_int,
        prepare: impl FnOnce() -> Option<B>,
    ) -> Result<(), ChannelError> {
        let _writer = self.writer.lock_or_recover();
        if !self.valid() {
            return Err(ChannelError::Faulted);
        }
        let prepared = prepare().ok_or(ChannelError::Preparation)?;
        let frame = prepared.as_ref();
        if !self.valid() {
            return Err(ChannelError::Faulted);
        }
        if frame.len() > MAX_FRAME_SIZE {
            return Err(ChannelError::FrameTooLarge {
                len: frame.len(),
                max: MAX_FRAME_SIZE,
            });
        }
        let sent = if let Carriage::Stream(stream) = &self.carriage {
            stream.1.send(&stream.0, frame)
        } else {
            // SAFETY: caller pins the authenticated transport.
            unsafe {
                let (child, slot) = crate::hew_node::listeners::carrier(transport, conn_id);
                super::handshake::send_frame(child, slot, frame)
            }
        };
        if !sent {
            self.interrupt();
            return Err(ChannelError::Transport);
        }
        Ok(())
    }

    /// Read a frame or return the capacity needed without consuming the frame.
    ///
    /// # Safety
    /// The caller pins the connection and is its sole reader.
    pub(super) unsafe fn recv(
        &self,
        transport: *mut HewTransport,
        conn_id: c_int,
        buf: &mut [u8],
    ) -> Option<usize> {
        if !self.valid() {
            return None;
        }
        // SAFETY: the caller is the sole reader and pins the transport.
        let length = unsafe { self.read_frame(transport, conn_id, buf) };
        if !matches!(length, Some(n) if n > 0) {
            self.interrupt();
            return None;
        }
        // Recheck trust after waiting for the peer.
        length.filter(|_| self.valid())
    }

    unsafe fn read_frame(
        &self,
        transport: *mut HewTransport,
        conn_id: c_int,
        buf: &mut [u8],
    ) -> Option<usize> {
        let length = if let Carriage::Stream(stream) = &self.carriage {
            stream.1.recv(&stream.0, buf)?
        } else {
            // SAFETY: the caller pins the transport, ops table and driver.
            let (child, conn_id) =
                unsafe { crate::hew_node::listeners::carrier(transport, conn_id) };
            // SAFETY: the child is owned by the pinned transport.
            let transport = unsafe { child.as_ref() }?;
            // SAFETY: the transport owns its live operations table.
            let recv = unsafe { transport.ops.as_ref() }?.recv?;
            // SAFETY: buf is writable for its advertised length.
            usize::try_from(unsafe {
                recv(
                    transport.r#impl,
                    conn_id,
                    buf.as_mut_ptr().cast(),
                    buf.len(),
                )
            })
            .ok()?
        };
        Some(length)
    }
}

/// Interrupt idle connections on withdrawal or expiry. Each reader owns
/// cleanup of its transport slot once it wakes.
pub(crate) fn expire_workload_channels(manager: &super::HewConnMgr) {
    if manager.auth.workload().is_some() {
        manager.connections.access(|connections| {
            for connection in connections {
                let _ = connection.channel.valid();
            }
        });
    }
}

#[cfg(feature = "quic")]
type MeshEvidence = unsafe fn(*mut HewTransport, c_int) -> Option<(Carriage, Evidence)>;

#[cfg(feature = "quic")]
static MESH_EVIDENCE: std::sync::OnceLock<MeshEvidence> = std::sync::OnceLock::new();

#[cfg(feature = "quic")]
pub(crate) fn register_mesh_evidence() {
    MESH_EVIDENCE.get_or_init(|| mesh_evidence);
}

#[cfg(feature = "quic")]
unsafe fn mesh_evidence(
    transport: *mut HewTransport,
    conn_id: c_int,
) -> Option<(Carriage, Evidence)> {
    // SAFETY: the lookup verifies the transport's operations table before access.
    if let Some(conn) = unsafe { crate::quic_mesh::authenticated_connection(transport, conn_id) } {
        let mut exporter = [0; 32];
        conn.export_keying_material(&mut exporter, crate::node_tls::EXPORTER_LABEL, &[])
            .ok()?;
        let chain = conn
            .peer_identity()?
            .downcast::<Vec<rustls_pki_types::CertificateDer<'static>>>()
            .ok()?;
        let usage = match conn.side() {
            quinn::Side::Client => webpki::KeyUsage::server_auth(),
            quinn::Side::Server => webpki::KeyUsage::client_auth(),
        };
        return Some((
            Carriage::Quic(Box::new(move || {
                conn.close(0u32.into(), b"node channel closed");
            })),
            Evidence {
                exporter,
                chain: *chain,
                usage,
            },
        ));
    }
    None
}

/// # Safety
/// The caller pins a live transport with an unpublished connection.
unsafe fn transport_evidence(
    transport: *mut HewTransport,
    conn_id: c_int,
) -> Option<(Carriage, Evidence)> {
    #[cfg(feature = "quic")]
    if let Some(evidence) = MESH_EVIDENCE.get() {
        // SAFETY: the registered callback checks its transport identity.
        if let Some(result) = unsafe { evidence(transport, conn_id) } {
            return Some(result);
        }
    }
    // SAFETY: the relay also checks its private operations table.
    let (endpoint, evidence) = unsafe { super::relay::transport::evidence(transport, conn_id) }?;
    Some((Carriage::Relay(endpoint), evidence))
}

/// Obtain fresh TLS exporter material before sending either node record.
/// This identifies the authenticated session even as workload keys rotate.
///
/// # Safety
/// The caller owns the unpublished transport slot for admission.
pub(super) unsafe fn establish(
    transport: *mut HewTransport,
    conn_id: c_int,
    auth: &PeerAuthSnapshot,
    origin: ConnectionOrigin,
) -> Result<(ChannelProtection, [u8; 32], Option<String>), ChannelRefusal> {
    // SAFETY: the caller pins the transport until admission completes.
    let (transport, conn_id) = unsafe { crate::hew_node::listeners::carrier(transport, conn_id) };
    // SAFETY: this child stays alive with the parent transport.
    let (
        carriage,
        Evidence {
            exporter,
            chain,
            usage,
        },
    ) = if let Some(socket) = unsafe { crate::transport::node_socket(transport, conn_id) } {
        let session =
            Tls::new(auth, origin == ConnectionOrigin::Dialled).ok_or(ChannelRefusal::Handshake)?;
        if !session.handshake(&socket) {
            return Err(ChannelRefusal::Handshake);
        }
        let evidence = session.evidence().ok_or(ChannelRefusal::Handshake)?;
        (Carriage::Stream(Box::new((socket, session))), evidence)
    } else {
        // SAFETY: caller's unpublished slot remains live for this lookup.
        unsafe { transport_evidence(transport, conn_id) }
            .ok_or(ChannelRefusal::UnprotectedTransport)?
    };
    if chain.is_empty() {
        return Err(ChannelRefusal::Handshake);
    }
    let (workload, id) = if let Some(source) = auth.workload() {
        let (id, lease) = source
            .admit_peer(&chain, usage)
            .map_err(|_| ChannelRefusal::Workload)?;
        (Some(lease), Some(id))
    } else {
        (None, None)
    };
    Ok((
        ChannelProtection {
            carriage,
            workload,
            writer: Mutex::new(()),
            faulted: AtomicBool::new(false),
            outbox: super::outbox::Outbox::default(),
        },
        exporter,
        id,
    ))
}
#[cfg(test)]
mod tests {
    use super::*;

    /// A transport whose sends fail while `fail` is set and are recorded
    /// otherwise.
    struct RecordingTransport {
        fail: std::sync::atomic::AtomicBool,
        sent: Mutex<Vec<Vec<u8>>>,
    }

    unsafe extern "C" fn record_send(
        impl_ptr: *mut std::ffi::c_void,
        _conn_id: c_int,
        data: *const std::ffi::c_void,
        len: usize,
    ) -> c_int {
        // SAFETY: the test installs a RecordingTransport as the impl payload.
        let state = unsafe { &*impl_ptr.cast::<RecordingTransport>() };
        if state.fail.load(std::sync::atomic::Ordering::Acquire) {
            return -1;
        }
        // SAFETY: send passes a sealed frame valid for len bytes.
        let bytes = unsafe { std::slice::from_raw_parts(data.cast::<u8>(), len) };
        state.sent.lock_or_recover().push(bytes.to_vec());
        c_int::try_from(len).expect("test frame fits c_int")
    }

    static RECORD_OPS: crate::transport::HewTransportOps = crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: Some(record_send),
        recv: None,
        close_conn: None,
        destroy: None,
    };

    fn recording_transport() -> (Box<RecordingTransport>, HewTransport) {
        let mut state = Box::new(RecordingTransport {
            fail: std::sync::atomic::AtomicBool::new(false),
            sent: Mutex::new(Vec::new()),
        });
        let transport = HewTransport {
            ops: &raw const RECORD_OPS,
            r#impl: std::ptr::from_mut(&mut *state).cast(),
        };
        (state, transport)
    }

    #[test]
    fn mesh_size_refusal_preserves_transport_and_subsequent_frames() {
        let local = ChannelProtection::test_transport();
        let (state, mut transport) = recording_transport();
        let limit = crate::transport::MAX_FRAME_SIZE;
        for len in [limit - 1, limit, limit + 1, 3] {
            // SAFETY: the test owns this recording transport and complete frame.
            let outcome = unsafe { local.send(&raw mut transport, 1, &vec![7u8; len]) };
            if len > limit {
                assert_eq!(
                    outcome,
                    Err(ChannelError::FrameTooLarge { len, max: limit })
                );
            } else {
                assert_eq!(outcome, Ok(()));
            }
        }
        let sent = state.sent.lock_or_recover();
        assert_eq!(sent.len(), 3, "size refusal must write no frame");
        for (frame, len) in sent.iter().zip([limit - 1, limit, 3]) {
            assert_eq!(frame.len(), len);
            assert!(frame.iter().all(|byte| *byte == 7));
        }
    }

    #[test]
    fn withdrawal_during_frame_preparation_prevents_the_write() {
        let mut channel = ChannelProtection::test_transport();
        let (lease, revoke) = crate::workload::revocable_lease();
        channel.workload = Some(lease);
        let (state, mut transport) = recording_transport();
        assert!(channel.valid());
        // SAFETY: the test owns the transport and its recording state throughout.
        let result = unsafe {
            channel.send_prepared(&raw mut transport, 1, || {
                revoke();
                Some(b"withdrawn")
            })
        };
        assert_eq!(result, Err(ChannelError::Faulted));
        assert!(!channel.valid());
        assert!(state.sent.lock_or_recover().is_empty());
    }

    #[test]
    fn failed_frame_send_faults_the_channel() {
        let local = ChannelProtection::test_transport();
        let (state, mut transport) = recording_transport();
        state.fail.store(true, std::sync::atomic::Ordering::Release);
        // SAFETY: the recording transport is live for every call.
        unsafe {
            assert_eq!(
                local.send(&raw mut transport, 1, b"first"),
                Err(ChannelError::Transport)
            );
            assert!(!local.valid());
            assert_eq!(local.recv(&raw mut transport, 1, &mut [0; 32]), None);
            state
                .fail
                .store(false, std::sync::atomic::Ordering::Release);
            assert_eq!(
                local.send(&raw mut transport, 1, b"second"),
                Err(ChannelError::Faulted)
            );
        }
        assert!(
            state.sent.lock_or_recover().is_empty(),
            "a faulted channel sends nothing"
        );
    }
}
