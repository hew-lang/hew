//! TLS over a duplex byte stream, shared by TCP sockets and logical relays.
//! The reader never waits for a blocked writer. Only the TLS state transitions
//! are serialized, with both directions doing blocking I/O outside that lock.

use std::io::{ErrorKind, Read, Write};
use std::sync::{Arc, Mutex};

use rustls::pki_types::CertificateDer;

use crate::node_tls::{session_configs, EXPORTER_LABEL, HEW_MESH_ALPN};
use crate::peer_binding::PeerAuthSnapshot;
use crate::transport::MAX_FRAME_SIZE;
use crate::util::MutexExt;

pub(in crate::connection) trait ByteStream {
    fn read_exact(&self, output: &mut [u8]) -> bool;
    fn write_all(&self, bytes: &[u8]) -> bool;
}

/// RFC 8446 section 5.2 limits a `TLSCiphertext` to 2^14 + 256 bytes.
const MAX_TLS_RECORD: usize = 16_384 + 256;
const HEADER: usize = 5;

#[derive(Default)]
struct Receive {
    // Reused scratch for exactly one encrypted record.
    record: Vec<u8>,
    // When the receiving buffer grows, retain the consumed length prefix.
    pending: Option<usize>,
}

pub(in crate::connection) struct Tls {
    connection: Mutex<rustls::Connection>,
    receive: Mutex<Receive>,
}

pub(in crate::connection) struct Evidence {
    pub(super) exporter: [u8; 32],
    pub(super) chain: Vec<CertificateDer<'static>>,
    pub(super) usage: webpki::KeyUsage,
}

impl Tls {
    pub(in crate::connection) fn new(auth: &PeerAuthSnapshot, initiator: bool) -> Option<Self> {
        let (server, client) = session_configs(auth).ok()?;
        let connection = if initiator {
            rustls::Connection::Client(
                rustls::ClientConnection::new(Arc::new(client), "hew-mesh.local".try_into().ok()?)
                    .ok()?,
            )
        } else {
            rustls::Connection::Server(rustls::ServerConnection::new(Arc::new(server)).ok()?)
        };
        Some(Self {
            connection: Mutex::new(connection),
            receive: Mutex::default(),
        })
    }

    /// Only the exclusive handshake owner or the serialized sender drains
    /// outbound records. Reader-generated key updates precede the next send.
    fn take_output(connection: &mut rustls::Connection, bytes: &mut Vec<u8>) -> bool {
        bytes.clear();
        while connection.wants_write() {
            if !matches!(connection.write_tls(bytes), Ok(n) if n > 0) {
                return false;
            }
        }
        true
    }

    fn read_record(&self, io: &impl ByteStream, receive: &mut Receive) -> bool {
        let record = &mut receive.record;
        record.resize(HEADER, 0);
        if !io.read_exact(record) {
            return false;
        }
        let length = usize::from(u16::from_be_bytes([record[3], record[4]]));
        if length > MAX_TLS_RECORD {
            return false;
        }
        record.resize(HEADER + length, 0);
        if !io.read_exact(&mut record[HEADER..]) {
            return false;
        }
        let mut remaining = record.as_slice();
        let mut connection = self.connection.lock_or_recover();
        while !remaining.is_empty() {
            if !matches!(connection.read_tls(&mut remaining), Ok(n) if n > 0)
                || connection.process_new_packets().is_err()
            {
                return false;
            }
        }
        true
    }

    pub(in crate::connection) fn handshake(&self, io: &impl ByteStream) -> bool {
        let mut receive = self.receive.lock_or_recover();
        let mut output = Vec::new();
        loop {
            let finished = {
                let mut connection = self.connection.lock_or_recover();
                if !Self::take_output(&mut connection, &mut output) {
                    return false;
                }
                !connection.is_handshaking()
            };
            if !output.is_empty() && !io.write_all(&output) {
                return false;
            }
            if finished {
                let connection = self.connection.lock_or_recover();
                return connection.alpn_protocol() == Some(HEW_MESH_ALPN)
                    && connection
                        .negotiated_key_exchange_group()
                        .is_some_and(|kx| kx.name() == rustls::NamedGroup::X25519MLKEM768)
                    && connection.handshake_kind() == Some(rustls::HandshakeKind::Full);
            }
            if !self.read_record(io, &mut receive) {
                return false;
            }
        }
    }

    pub(in crate::connection) fn evidence(&self) -> Option<Evidence> {
        let connection = self.connection.lock_or_recover();
        let exporter = connection
            .export_keying_material([0; 32], EXPORTER_LABEL, Some(&[]))
            .ok()?;
        Some(Evidence {
            exporter,
            chain: connection.peer_certificates()?.to_vec(),
            // Relayed connections use either TLS role at the endpoint.
            usage: match &*connection {
                rustls::Connection::Client(_) => webpki::KeyUsage::server_auth(),
                rustls::Connection::Server(_) => webpki::KeyUsage::client_auth(),
            },
        })
    }

    pub(in crate::connection) fn send(&self, io: &impl ByteStream, payload: &[u8]) -> bool {
        if payload.len() > MAX_FRAME_SIZE {
            return false;
        }
        let length = u32::try_from(payload.len())
            .expect("bounded frame")
            .to_le_bytes();
        let mut output = Vec::new();
        let mut input = payload.chunks(16_384);
        let mut piece = input.next().unwrap_or_default();
        let mut header = Some(length);
        loop {
            {
                let mut connection = self.connection.lock_or_recover();
                if let Some(header) = header.take() {
                    if connection.writer().write_all(&header).is_err() {
                        return false;
                    }
                }
                if connection.writer().write_all(piece).is_err()
                    || !Self::take_output(&mut connection, &mut output)
                {
                    return false;
                }
            }
            if !io.write_all(&output) {
                return false;
            }
            let Some(next) = input.next() else {
                return true;
            };
            piece = next;
        }
    }

    fn read_plaintext(
        &self,
        io: &impl ByteStream,
        receive: &mut Receive,
        mut output: &mut [u8],
    ) -> Option<()> {
        while !output.is_empty() {
            let result = self.connection.lock_or_recover().reader().read(output);
            match result {
                Ok(0) => return None,
                Ok(n) => output = &mut output[n..],
                Err(error) if error.kind() == ErrorKind::WouldBlock => {
                    if !self.read_record(io, receive) {
                        return None;
                    }
                }
                Err(_) => return None,
            }
        }
        Some(())
    }

    pub(in crate::connection) fn recv(
        &self,
        io: &impl ByteStream,
        output: &mut [u8],
    ) -> Option<usize> {
        let mut receive = self.receive.lock_or_recover();
        let length = if let Some(length) = receive.pending {
            length
        } else {
            let mut header = [0; 4];
            self.read_plaintext(io, &mut receive, &mut header)?;
            usize::try_from(u32::from_le_bytes(header)).ok()?
        };
        if length == 0 || length > MAX_FRAME_SIZE {
            return None;
        }
        if length > output.len() {
            receive.pending = Some(length);
            return Some(length);
        }
        self.read_plaintext(io, &mut receive, &mut output[..length])?;
        receive.pending = None;
        Some(length)
    }
}
