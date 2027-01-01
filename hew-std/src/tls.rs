//! Hew `std::net::tls` — TLS client connections.
//!
//! Exposes a blocking C ABI over rustls for TLS client connections.
//! All `extern "C"` functions are designed to be called from compiled Hew
//! programs via FFI. `host` and the result of [`hew_tls_last_error`] use
//! managed UTF-8 strings; null is the canonical empty string.
mod native_io;
use crate::socket_io::CancellableTcp;

use std::io::{self, Read, Write};
use std::net::TcpStream;
use std::os::raw::c_int;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, OnceLock, PoisonError};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::async_io::library::SocketCancellation;
use hew_runtime::bytes::{hew_bytes_from_static, BytesTriple};
use hew_runtime::parse_error_slot::{self, ErrorMetadata, ErrorSlotKind};
use hew_runtime::transport::{AttachCallback, NativeActorToken, NativeAttachment};
use rustls::pki_types::ServerName;
use rustls::RootCertStore;

/// Maximum bytes read in a single [`hew_tls_read`] call (one full TLS record).
const READ_BUFFER_SIZE: usize = 16_384;
/// Maximum encrypted TLS record size on the wire (RFC 8446 / rustls deframer).
const WIRE_READ_BUFFER_SIZE: usize = 18_432;
/// Upper bound on retained ciphertext write-buffer capacity between calls.
const MAX_RETAINED_WRITE_CAPACITY: usize = 65_536;
const TLS_STATUS_SUCCESS: c_int = 0;
const TLS_STATUS_RETRYABLE: c_int = 1;
const TLS_STATUS_TLS_ERROR: c_int = 2;
const TLS_STATUS_IO_ERROR: c_int = 3;

// ── Opaque handle ─────────────────────────────────────────────────────────────

/// Socket read half with its own wire buffer so ciphertext already pulled from
/// the OS socket is never lost if rustls's deframer or plaintext buffer fills.
struct ReadHalf {
    sock: CancellableTcp,
    buf: Vec<u8>,
    pos: usize,
    len: usize,
}

impl ReadHalf {
    fn new(sock: CancellableTcp) -> Self {
        Self {
            sock,
            buf: Vec::new(),
            pos: 0,
            len: 0,
        }
    }

    fn ensure_buf(&mut self) {
        if self.buf.is_empty() {
            self.buf.resize(WIRE_READ_BUFFER_SIZE, 0);
        }
    }
}

/// Socket write half with a pending ciphertext queue so partial or retryable
/// socket writes never drop or reorder encrypted TLS records.
struct WriteHalf {
    sock: CancellableTcp,
    pending: Vec<u8>,
    pending_offset: usize,
}

impl WriteHalf {
    fn new(sock: CancellableTcp) -> Self {
        Self {
            sock,
            pending: Vec::new(),
            pending_offset: 0,
        }
    }

    fn has_pending(&self) -> bool {
        self.pending_offset < self.pending.len()
    }

    fn sync_pending_flag(&self, inner: &TlsShared) {
        inner
            .has_pending_write
            .store(self.has_pending(), Ordering::Release);
    }

    fn flush_pending(&mut self, inner: &TlsShared, deadline: Option<Instant>) -> io::Result<()> {
        let result = (|| {
            while self.pending_offset < self.pending.len() {
                match self
                    .sock
                    .write_with_deadline(&self.pending[self.pending_offset..], deadline)
                {
                    Ok(0) => {
                        return Err(io::Error::new(
                            io::ErrorKind::WriteZero,
                            "failed to write whole TLS record",
                        ));
                    }
                    Ok(n) => self.pending_offset += n,
                    Err(err) if err.kind() == io::ErrorKind::Interrupted => {}
                    Err(err) => return Err(err),
                }
            }
            self.pending.clear();
            self.pending_offset = 0;
            if self.pending.capacity() > MAX_RETAINED_WRITE_CAPACITY {
                self.pending.shrink_to(MAX_RETAINED_WRITE_CAPACITY);
            }
            Ok(())
        })();
        self.sync_pending_flag(inner);
        result
    }
}

/// TLS stream inner state shared between the caller, async I/O jobs, and any
/// attached background reader thread.
///
/// Socket I/O is split into independent `read_io` and `write_io` halves while
/// `conn` holds only the in-memory `rustls::ClientConnection` state machine.
/// `conn` is never held across a blocking socket syscall, so an active-mode
/// reader parked in `read_io` never stalls concurrent `hew_tls_write` calls.
///
/// Strict lock hierarchy (never acquire an earlier lock while holding a later one):
/// `reader` < `read_io` < `write_io` < `conn`.
///
/// `conn` is always a leaf lock and `write_io` never acquires `read_io`, so
/// deadlock between readers, writers, and close is impossible.
type TlsInner = Arc<TlsShared>;

pub struct TlsShared {
    conn: Mutex<Option<rustls::ClientConnection>>,
    read_io: Mutex<Option<ReadHalf>>,
    write_io: Mutex<Option<WriteHalf>>,
    /// Independent handle used to interrupt blocking socket I/O before join.
    shutdown: Option<TcpStream>,
    closed: AtomicBool,
    /// `true` while `write_io`'s `pending` buffer holds unsent ciphertext.
    ///
    /// Checked by `read_from_tls` so ciphertext stranded after a partial write
    /// is flushed before blocking for the peer's response.
    has_pending_write: AtomicBool,
    /// Join handle for the background reader spawned by [`hew_tls_attach_native`].
    ///
    /// `hew_tls_close` joins this handle before returning so the reader is
    /// deterministically reaped — mirroring `websocket.rs::join_reader`.
    ///
    /// ATOMICITY: the check-then-store in `hew_tls_attach_native` holds this lock
    /// across both operations so two concurrent callers cannot both pass the
    /// `is_some()` guard and both spawn a reader.
    reader: Mutex<Option<JoinHandle<()>>>,
    /// Set to `true` (Release) by the reader thread just before it exits.
    ///
    /// `hew_tls_close` joins the reader, so this flag is guaranteed to be
    /// `true` the instant `hew_tls_close` returns.
    reader_exited: AtomicBool,
}

impl TlsShared {
    /// Drop both socket halves and the TLS state without nesting locks.
    fn clear_io(&self) {
        self.closed.store(true, Ordering::Release);
        self.has_pending_write.store(false, Ordering::Release);
        *self.read_io.lock().unwrap_or_else(PoisonError::into_inner) = None;
        *self.write_io.lock().unwrap_or_else(PoisonError::into_inner) = None;
        *self.conn.lock().unwrap_or_else(PoisonError::into_inner) = None;
    }
}

impl std::fmt::Debug for TlsShared {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TlsShared")
            .field("closed", &self.closed)
            .finish_non_exhaustive()
    }
}

/// An established TLS connection.
///
/// The inner state is `Arc`-shared so an attached reader thread can hold a
/// reference while the caller retains write access.
/// Must be closed with [`hew_tls_close`].
#[derive(Debug)]
pub struct HewTlsStream {
    inner: TlsInner,
}

impl HewTlsStream {
    /// Wrap an already-established `StreamOwned` for the behavioural reader test.
    ///
    /// The production path (`hew_tls_connect`) always validates against the
    /// webpki roots, which cannot trust a self-signed loopback cert. This
    /// constructor lets the loopback test inject a client connection whose
    /// config trusts the test CA, so the real `hew_tls_attach_native` reader and
    /// `hew_tls_close` reap path are exercised against an encrypted round-trip.
    #[cfg(test)]
    fn from_stream(
        stream: rustls::StreamOwned<rustls::ClientConnection, TcpStream>,
    ) -> *mut HewTlsStream {
        let (conn, sock) = stream.into_parts();
        let write_sock = sock.try_clone().expect("clone test TLS write socket");
        let shutdown = sock.try_clone().expect("clone test TLS shutdown socket");
        Box::into_raw(Box::new(HewTlsStream {
            inner: Arc::new(TlsShared {
                conn: Mutex::new(Some(conn)),
                read_io: Mutex::new(Some(ReadHalf::new(
                    CancellableTcp::new(sock).expect("test TLS read socket timeouts"),
                ))),
                write_io: Mutex::new(Some(WriteHalf::new(
                    CancellableTcp::new(write_sock).expect("test TLS write socket timeouts"),
                ))),
                shutdown: Some(shutdown),
                closed: AtomicBool::new(false),
                has_pending_write: AtomicBool::new(false),
                reader: Mutex::new(None),
                reader_exited: AtomicBool::new(false),
            }),
        }))
    }
}

#[repr(C)]
#[derive(Debug)]
pub struct HewTlsWriteResult {
    written: c_int,
    status: c_int,
}

#[repr(C)]
#[derive(Debug)]
pub struct HewTlsReadResult {
    data: BytesTriple,
    status: c_int,
}

// Layout matches `TlsWriteFfiResult` (`{ written: i32, status: i32 }`) and
// `TlsReadFfiResult` (`{ data: bytes, status: i32 }`) in `std/net/tls/tls.hew`.
const _: () = {
    assert!(std::mem::size_of::<c_int>() == std::mem::size_of::<i32>());
    assert!(std::mem::align_of::<c_int>() == std::mem::align_of::<i32>());

    assert!(std::mem::size_of::<HewTlsWriteResult>() == 8);
    assert!(std::mem::align_of::<HewTlsWriteResult>() == std::mem::align_of::<i32>());
    assert!(std::mem::offset_of!(HewTlsWriteResult, written) == 0);
    assert!(std::mem::offset_of!(HewTlsWriteResult, status) == 4);

    let bytes_size = std::mem::size_of::<BytesTriple>();
    let bytes_align = std::mem::align_of::<BytesTriple>();
    let expected_read_size =
        (bytes_size + std::mem::size_of::<i32>()).next_multiple_of(bytes_align);
    assert!(std::mem::offset_of!(HewTlsReadResult, data) == 0);
    assert!(std::mem::offset_of!(HewTlsReadResult, status) == bytes_size);
    assert!(std::mem::align_of::<HewTlsReadResult>() == bytes_align);
    assert!(std::mem::size_of::<HewTlsReadResult>() == expected_read_size);
};

// ── Helpers ───────────────────────────────────────────────────────────────────

pub(crate) fn tls_provider() -> Arc<rustls::crypto::CryptoProvider> {
    static PROVIDER: OnceLock<Arc<rustls::crypto::CryptoProvider>> = OnceLock::new();
    Arc::clone(PROVIDER.get_or_init(|| Arc::new(rustls::crypto::aws_lc_rs::default_provider())))
}

/// The provider for connections that must not rest on elliptic curves alone.
fn post_quantum_provider() -> Arc<rustls::crypto::CryptoProvider> {
    use rustls::crypto::aws_lc_rs::kx_group;
    static PROVIDER: OnceLock<Arc<rustls::crypto::CryptoProvider>> = OnceLock::new();
    Arc::clone(PROVIDER.get_or_init(|| {
        Arc::new(rustls::crypto::CryptoProvider {
            kx_groups: vec![
                kx_group::X25519MLKEM768,
                kx_group::SECP256R1MLKEM768,
                kx_group::SECP384R1MLKEM1024,
            ],
            ..rustls::crypto::aws_lc_rs::default_provider()
        })
    }))
}

/// Which key exchanges a client accepts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum KeyExchange {
    /// Hybrid ML-KEM first, and elliptic curves alone when the server has
    /// nothing better.
    Any,
    /// Only the hybrids, over TLS 1.3.
    PostQuantum,
}

/// Start a client configuration that accepts only `key_exchange`.
pub(crate) fn client_builder(
    key_exchange: KeyExchange,
) -> Result<rustls::ConfigBuilder<rustls::ClientConfig, rustls::WantsVerifier>, rustls::Error> {
    match key_exchange {
        KeyExchange::Any => rustls::ClientConfig::builder_with_provider(tls_provider())
            .with_protocol_versions(rustls::DEFAULT_VERSIONS),
        KeyExchange::PostQuantum => {
            rustls::ClientConfig::builder_with_provider(post_quantum_provider())
                .with_protocol_versions(&[&rustls::version::TLS13])
        }
    }
}

/// Which certificate authorities a client trusts.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Trust<'a> {
    /// The Mozilla root programme bundled at build time (`webpki-roots`).
    Bundled,
    /// Only the PEM certificates given.
    Pem(&'a [u8]),
}

/// What the Hew side's `trust` integer means: bit 0 trusts only the PEM
/// certificates given, and bit 1 refuses a key exchange without ML-KEM.
const TLS_TRUST_PEM: c_int = 1;
const TLS_REQUIRE_POST_QUANTUM: c_int = 2;

/// Read a `trust` integer, or `None` when it has other bits.
pub(crate) fn client_policy(trust: c_int, pem: &[u8]) -> Option<(Trust<'_>, KeyExchange)> {
    if trust & !(TLS_TRUST_PEM | TLS_REQUIRE_POST_QUANTUM) != 0 {
        return None;
    }
    let roots = if trust & TLS_TRUST_PEM == 0 {
        Trust::Bundled
    } else {
        Trust::Pem(pem)
    };
    let key_exchange = if trust & TLS_REQUIRE_POST_QUANTUM == 0 {
        KeyExchange::Any
    } else {
        KeyExchange::PostQuantum
    };
    Some((roots, key_exchange))
}

/// Connect failure classes, reported with an OS errno where one exists.
pub(crate) const TLS_CONNECT_INVALID_ARGUMENT: c_int = 1;
pub(crate) const TLS_CONNECT_TIMED_OUT: c_int = 2;
const TLS_CONNECT_OS: c_int = 3;
const TLS_CONNECT_TLS: c_int = 4;

/// Why a client connect failed: a class, an OS errno (0 when none), a canonical
/// `IO_ERROR_KIND_*` tag (0 when unclassified) and the detail `last_error()`
/// reports.
#[derive(Debug)]
pub(crate) struct ConnectFailure {
    pub(crate) class: c_int,
    pub(crate) errno: i64,
    pub(crate) kind: i32,
    pub(crate) message: String,
}

impl ConnectFailure {
    pub(crate) fn invalid(message: impl Into<String>) -> Self {
        Self {
            class: TLS_CONNECT_INVALID_ARGUMENT,
            errno: 0,
            kind: hew_runtime::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
            message: message.into(),
        }
    }

    fn timed_out(stage: &str) -> Self {
        Self {
            class: TLS_CONNECT_TIMED_OUT,
            errno: 0,
            kind: hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT,
            message: format!("{stage} timed out"),
        }
    }

    /// Classify an I/O error from the TCP connect or the handshake: rustls
    /// reports protocol and verification failures as `InvalidData`.
    pub(crate) fn from_io(stage: &str, err: &io::Error) -> Self {
        match err.kind() {
            io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut => Self {
                class: TLS_CONNECT_TIMED_OUT,
                errno: err.raw_os_error().map_or(0, i64::from),
                kind: hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT,
                message: format!("{stage} timed out"),
            },
            io::ErrorKind::InvalidData => Self {
                class: TLS_CONNECT_TLS,
                errno: 0,
                kind: hew_runtime::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
                message: format!("{stage}: {err}"),
            },
            _ => Self {
                class: TLS_CONNECT_OS,
                errno: err.raw_os_error().map_or(0, i64::from),
                kind: tls_io_error_kind(err),
                message: format!("{stage}: {err}"),
            },
        }
    }
}

// A later read or write replaces the I/O error but leaves the most recent
// connect outcome available to the connect accessors.
fn set_connect_failure(kind: i32, errno: i64) {
    if kind == 0 {
        parse_error_slot::clear_error(ErrorSlotKind::TlsConnect);
    } else {
        parse_error_slot::set_error_with_metadata(
            ErrorSlotKind::TlsConnect,
            ErrorMetadata {
                kind,
                errno,
                limit: 0,
            },
            "",
        );
    }
}

fn build_client_config(
    roots: RootCertStore,
    key_exchange: KeyExchange,
) -> Result<Arc<rustls::ClientConfig>, ConnectFailure> {
    let config = client_builder(key_exchange)
        .map_err(|err| ConnectFailure::invalid(format!("tls configuration: {err}")))?
        .with_root_certificates(roots)
        .with_no_client_auth();
    Ok(Arc::new(config))
}

/// Build the verified client configuration for raw TLS and secure WebSocket.
/// Verification is always on.
///
/// `Trust::Bundled` is cached process-wide for each key exchange, so
/// connections share the parsed Mozilla root store and rustls's default
/// in-memory session resumption cache (256-slot FIFO cache covering up to 32
/// server names and 8 TLS 1.3 tickets per server). `Trust::Pem` always builds an isolated `ClientConfig`.
pub(crate) fn client_config(
    trust: Trust<'_>,
    key_exchange: KeyExchange,
) -> Result<Arc<rustls::ClientConfig>, ConnectFailure> {
    match trust {
        Trust::Bundled => {
            type Config = OnceLock<Result<Arc<rustls::ClientConfig>, String>>;
            static ANY: Config = OnceLock::new();
            static POST_QUANTUM: Config = OnceLock::new();
            let config = match key_exchange {
                KeyExchange::Any => &ANY,
                KeyExchange::PostQuantum => &POST_QUANTUM,
            };
            config
                .get_or_init(|| {
                    let mut roots = RootCertStore::empty();
                    roots.extend(webpki_roots::TLS_SERVER_ROOTS.iter().cloned());
                    build_client_config(roots, key_exchange).map_err(|failure| failure.message)
                })
                .as_ref()
                .map(Arc::clone)
                .map_err(|message| ConnectFailure::invalid(message.clone()))
        }
        Trust::Pem(pem) => {
            use rustls::pki_types::pem::PemObject;
            let mut roots = RootCertStore::empty();
            let certificates = rustls::pki_types::CertificateDer::pem_slice_iter(pem)
                .collect::<Result<Vec<_>, _>>()
                .map_err(|err| ConnectFailure::invalid(format!("trust PEM: {err}")))?;
            if certificates.is_empty() {
                return Err(ConnectFailure::invalid("trust PEM holds no certificate"));
            }
            for certificate in certificates {
                roots
                    .add(certificate)
                    .map_err(|err| ConnectFailure::invalid(format!("trust PEM: {err}")))?;
            }
            build_client_config(roots, key_exchange)
        }
    }
}

/// Bound the socket APIs by the operation budget, including time already
/// spent in the pool queue. Retries and redirects share this same instant.
pub(crate) fn connection_deadline(
    handshake: Option<Duration>,
    cancellation: Option<&SocketCancellation>,
) -> Option<Instant> {
    let now = Instant::now();
    handshake
        .into_iter()
        .chain(cancellation.and_then(SocketCancellation::remaining))
        .min()
        .map(|limit| now.checked_add(limit).unwrap_or(now))
}

/// The time left before `deadline`, or `TimedOut` once it has passed.
fn remaining(deadline: Option<Instant>, stage: &str) -> Result<Option<Duration>, ConnectFailure> {
    let Some(deadline) = deadline else {
        return Ok(None);
    };
    let left = deadline.saturating_duration_since(Instant::now());
    if left.is_zero() {
        return Err(ConnectFailure::timed_out(stage));
    }
    Ok(Some(left))
}

/// Open a TCP connection to `host:port`, trying each resolved address in
/// turn, within `deadline`.
pub(crate) fn connect_tcp(
    host: &str,
    port: u16,
    deadline: Option<Instant>,
    cancellation: Option<&SocketCancellation>,
) -> Result<TcpStream, ConnectFailure> {
    use std::net::ToSocketAddrs;
    let check_active = |stage| {
        if cancellation.is_some_and(SocketCancellation::is_explicitly_cancelled) {
            return Err(ConnectFailure::from_io(
                stage,
                &io::ErrorKind::Interrupted.into(),
            ));
        }
        if cancellation.is_some_and(SocketCancellation::is_timed_out) {
            return Err(ConnectFailure::timed_out(stage));
        }
        remaining(deadline, stage)
    };
    let _ = check_active("resolve")?;
    let addresses =
        hew_runtime::generator::host("use the network", || (host, port).to_socket_addrs())
            .map_err(|err| ConnectFailure::from_io("resolve", &err))?;
    let mut last = ConnectFailure::invalid(format!("{host} resolved to no address"));
    for address in addresses {
        let attempt = match check_active("connect")? {
            Some(left) => hew_runtime::generator::host("use the network", || {
                TcpStream::connect_timeout(&address, left)
            }),
            None => hew_runtime::generator::host("use the network", || TcpStream::connect(address)),
        };
        match attempt {
            Ok(tcp) => return Ok(tcp),
            Err(err) => last = ConnectFailure::from_io("connect", &err),
        }
    }
    Err(last)
}

// rustls may perform several syscalls inside one complete_io call.
struct HandshakeIo<'a> {
    tcp: &'a mut TcpStream,
    deadline: Option<Instant>,
}

impl HandshakeIo<'_> {
    fn remaining(&self) -> io::Result<Option<Duration>> {
        self.deadline
            .map(|deadline| {
                deadline
                    .checked_duration_since(Instant::now())
                    .filter(|left| !left.is_zero())
                    .ok_or_else(|| io::ErrorKind::TimedOut.into())
            })
            .transpose()
    }
}

impl Read for HandshakeIo<'_> {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        self.tcp.set_read_timeout(self.remaining()?)?;
        self.tcp.read(buffer)
    }
}

impl Write for HandshakeIo<'_> {
    fn write(&mut self, buffer: &[u8]) -> io::Result<usize> {
        self.tcp.set_write_timeout(self.remaining()?)?;
        self.tcp.write(buffer)
    }

    fn flush(&mut self) -> io::Result<()> {
        check_deadline(self.deadline)?;
        self.tcp.flush()
    }
}

/// Drive a client handshake to completion within `deadline`, bounding each
/// socket read and write by the time left.
pub(crate) fn complete_handshake(
    connection: &mut rustls::ClientConnection,
    tcp: &mut TcpStream,
    deadline: Option<Instant>,
) -> Result<(), ConnectFailure> {
    let mut transport = HandshakeIo { tcp, deadline };
    while connection.is_handshaking() {
        connection
            .complete_io(&mut transport)
            .map_err(|err| ConnectFailure::from_io("handshake", &err))?;
    }
    remaining(deadline, "handshake").map(|_| ())
}

/// Per-operation socket timeout after the handshake; zero means none.
pub(crate) fn io_timeout(ms: i64) -> Option<Duration> {
    u64::try_from(ms)
        .ok()
        .filter(|ms| *ms > 0)
        .map(Duration::from_millis)
}

fn connect_tls(
    host: &str,
    port: u16,
    (trust, key_exchange): (Trust<'_>, KeyExchange),
    handshake_ms: i64,
    io_ms: i64,
    cancellation: Option<&SocketCancellation>,
) -> Result<HewTlsStream, ConnectFailure> {
    let deadline = connection_deadline(io_timeout(handshake_ms), cancellation);
    let server_name = ServerName::try_from(host.to_string())
        .map_err(|err| ConnectFailure::invalid(format!("server name {host:?}: {err}")))?;
    let config = client_config(trust, key_exchange)?;
    let mut tcp = connect_tcp(host, port, deadline, cancellation)?;
    if let Some(cancellation) = cancellation {
        cancellation
            .bind(&tcp)
            .map_err(|err| ConnectFailure::from_io("connect TLS", &err))?;
    }
    let mut connection = rustls::ClientConnection::new(config, server_name)
        .map_err(|err| ConnectFailure::invalid(format!("tls client: {err}")))?;
    complete_handshake(&mut connection, &mut tcp, deadline)?;
    let timeout = io_timeout(io_ms);
    tcp.set_read_timeout(timeout)
        .and_then(|()| tcp.set_write_timeout(timeout))
        .map_err(|err| ConnectFailure::from_io("socket timeout", &err))?;
    let write_tcp = tcp
        .try_clone()
        .map_err(|err| ConnectFailure::from_io("clone socket for write", &err))?;
    let shutdown = tcp
        .try_clone()
        .map_err(|err| ConnectFailure::from_io("clone socket for shutdown", &err))?;
    let read_io = ReadHalf::new(
        CancellableTcp::new(tcp).map_err(|err| ConnectFailure::from_io("socket timeout", &err))?,
    );
    let write_io = WriteHalf::new(
        CancellableTcp::new(write_tcp)
            .map_err(|err| ConnectFailure::from_io("socket timeout", &err))?,
    );
    Ok(HewTlsStream {
        inner: Arc::new(TlsShared {
            conn: Mutex::new(Some(connection)),
            read_io: Mutex::new(Some(read_io)),
            write_io: Mutex::new(Some(write_io)),
            shutdown: Some(shutdown),
            closed: AtomicBool::new(false),
            has_pending_write: AtomicBool::new(false),
            reader: Mutex::new(None),
            reader_exited: AtomicBool::new(false),
        }),
    })
}

fn tls_io_error_kind(err: &io::Error) -> i32 {
    use hew_runtime::stream_error::{
        errno_kind_tag, io_error_kind_tag, IO_ERROR_KIND_ADDRESS_IN_USE,
        IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE, IO_ERROR_KIND_CONNECTION_CLOSED,
        IO_ERROR_KIND_CONNECTION_REFUSED, IO_ERROR_KIND_TIMED_OUT, IO_ERROR_KIND_UNCLASSIFIED,
    };
    let kind = match err.kind() {
        io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut => IO_ERROR_KIND_TIMED_OUT,
        io::ErrorKind::UnexpectedEof
        | io::ErrorKind::BrokenPipe
        | io::ErrorKind::ConnectionReset
        | io::ErrorKind::ConnectionAborted
        | io::ErrorKind::NotConnected => IO_ERROR_KIND_CONNECTION_CLOSED,
        io::ErrorKind::ConnectionRefused => IO_ERROR_KIND_CONNECTION_REFUSED,
        io::ErrorKind::AddrInUse => IO_ERROR_KIND_ADDRESS_IN_USE,
        io::ErrorKind::AddrNotAvailable => IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE,
        other => io_error_kind_tag(other),
    };
    if kind != IO_ERROR_KIND_UNCLASSIFIED {
        kind
    } else if let Some(raw) = err.raw_os_error() {
        errno_kind_tag(raw)
    } else {
        IO_ERROR_KIND_UNCLASSIFIED
    }
}

fn set_tls_last_error(msg: impl Into<String>) {
    parse_error_slot::set_error(ErrorSlotKind::Tls, msg);
}

fn set_tls_last_error_full(errno: i64, kind: i32, msg: impl Into<String>) {
    parse_error_slot::set_error_with_metadata(
        ErrorSlotKind::Tls,
        ErrorMetadata {
            kind,
            errno,
            limit: 0,
        },
        msg,
    );
}

fn set_tls_last_error_from_io(err: &io::Error, msg: impl Into<String>) {
    let errno = err.raw_os_error().map_or(0, i64::from);
    let kind = tls_io_error_kind(err);
    set_tls_last_error_full(errno, kind, msg);
}

fn clear_tls_last_error() {
    parse_error_slot::clear_error(ErrorSlotKind::Tls);
}

fn get_tls_last_error() -> String {
    parse_error_slot::get_error(ErrorSlotKind::Tls).unwrap_or_default()
}

fn get_tls_last_errno() -> i64 {
    parse_error_slot::get_errno(ErrorSlotKind::Tls)
}

fn get_tls_last_error_kind() -> i32 {
    parse_error_slot::get_metadata(ErrorSlotKind::Tls).kind
}

/// An empty, non-owning `BytesTriple` — the TLS read EOF/error sentinel.
///
/// Mirrors `hew_tcp_read`'s empty-triple convention (`transport.rs`): a null
/// `ptr` with `len == 0` is a no-op for `hew_bytes_drop`, so returning this on
/// EOF/error leaks nothing, and the record's drop of the unconsumed `data`
/// field is a no-op.
fn empty_bytes_triple() -> BytesTriple {
    BytesTriple {
        ptr: std::ptr::null_mut(),
        offset: 0,
        len: 0,
    }
}

fn classify_tls_error(op: &str, err: &io::Error) -> (c_int, String) {
    match err.kind() {
        io::ErrorKind::WouldBlock => (TLS_STATUS_RETRYABLE, format!("{op}: would block")),
        io::ErrorKind::TimedOut => (TLS_STATUS_RETRYABLE, format!("{op}: timed out")),
        io::ErrorKind::InvalidData => (
            TLS_STATUS_TLS_ERROR,
            format!("{op}: tls alert/protocol error: {err}"),
        ),
        _ => (TLS_STATUS_IO_ERROR, format!("{op}: io error: {err}")),
    }
}

fn write_out_status(out_status: *mut c_int, status: c_int) -> bool {
    if out_status.is_null() {
        return false;
    }
    // SAFETY: caller provided a non-null `out_status` pointer.
    unsafe { *out_status = status };
    true
}

fn read_tls_vec<R: Read>(reader: &mut R, size: c_int) -> HewTlsReadResult {
    let empty = empty_bytes_triple();
    let buf_size = if size == 0 {
        0
    } else {
        usize::try_from(size)
            .unwrap_or(READ_BUFFER_SIZE)
            .min(READ_BUFFER_SIZE)
    };
    if buf_size == 0 {
        clear_tls_last_error();
        return HewTlsReadResult {
            data: empty,
            status: TLS_STATUS_SUCCESS,
        };
    }

    let mut buf = [0u8; READ_BUFFER_SIZE];
    match reader.read(&mut buf[..buf_size]) {
        Ok(0) => {
            clear_tls_last_error();
            HewTlsReadResult {
                data: empty,
                status: TLS_STATUS_SUCCESS,
            }
        }
        Ok(n) => {
            clear_tls_last_error();
            // Bound the copy by a real subslice: an out-of-contract `n` from a
            // misbehaving reader panics here instead of reaching the unsafe copy.
            let chunk = &buf[..n];
            #[expect(
                clippy::cast_possible_truncation,
                reason = "reads are bounded by READ_BUFFER_SIZE, which fits u32"
            )]
            let len = chunk.len() as u32;
            // SAFETY: `chunk` is a live subslice valid for `chunk.len()` bytes;
            // `hew_bytes_from_static` copies them into a fresh, refcount-1 bytes
            // allocation the caller owns (mirrors `hew_tcp_read`'s construction,
            // transport.rs).
            let data = unsafe { hew_bytes_from_static(chunk.as_ptr(), len) };
            HewTlsReadResult {
                data,
                status: TLS_STATUS_SUCCESS,
            }
        }
        Err(err) => {
            let (status, message) = classify_tls_error("hew_tls_read", &err);
            set_tls_last_error_from_io(&err, message);
            HewTlsReadResult {
                data: empty,
                status,
            }
        }
    }
}

// ── FFI exports ───────────────────────────────────────────────────────────────

fn record_connect_failure(failure: &ConnectFailure) {
    set_connect_failure(failure.class, failure.errno);
    set_tls_last_error_full(
        failure.errno,
        failure.kind,
        format!("tls.connect: {}", failure.message),
    );
}

/// Open a verified TLS connection to `host:port` and complete its handshake.
///
/// Bit 0 of `trust` trusts only the certificates in `pem` instead of the
/// bundled roots, and bit 1 refuses a key exchange without ML-KEM.
/// `handshake_ms` bounds the TCP connect and the handshake together; `io_ms`
/// then bounds each read and write. Zero means no bound. Returns null on failure, with the class and errno in [`hew_tls_connect_failure`] and
/// [`hew_tls_connect_errno`] and the detail in [`hew_tls_last_error`].
///
/// # Safety
///
/// `host` must be null (canonical empty) or a live managed string handle;
/// `pem` must be null or a live `BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_tls_connect(
    host: *const HewString,
    port: c_int,
    trust: c_int,
    pem: *const BytesTriple,
    handshake_ms: i64,
    io_ms: i64,
) -> *mut HewTlsStream {
    // SAFETY: host borrows a live managed string or canonical empty.
    let host_str = unsafe { string_as_str(host) };
    // SAFETY: the caller passes a live triple or null.
    let pem_bytes = unsafe { bytes_view(pem) };
    let attempt = connect_validated(host_str, port, trust, pem_bytes, handshake_ms, io_ms, None);
    match attempt {
        Ok(stream) => {
            set_connect_failure(0, 0);
            clear_tls_last_error();
            Box::into_raw(Box::new(stream))
        }
        Err(failure) => {
            record_connect_failure(&failure);
            std::ptr::null_mut()
        }
    }
}

fn connect_validated(
    host: &str,
    port: c_int,
    trust: c_int,
    pem: &[u8],
    handshake_ms: i64,
    io_ms: i64,
    cancellation: Option<&SocketCancellation>,
) -> Result<HewTlsStream, ConnectFailure> {
    let policy = client_policy(trust, pem);
    if host.is_empty() {
        Err(ConnectFailure::invalid("host is empty"))
    } else if let (Ok(port), Some(policy)) = (u16::try_from(port), policy) {
        connect_tls(host, port, policy, handshake_ms, io_ms, cancellation)
    } else {
        Err(ConnectFailure::invalid(format!("invalid port {port}")))
    }
}

/// The failure class of the caller's last failed connect: `1` invalid
/// argument, `2` timed out, `3` OS error, `4` TLS (verification or protocol).
#[no_mangle]
pub extern "C" fn hew_tls_connect_failure() -> c_int {
    parse_error_slot::get_metadata(ErrorSlotKind::TlsConnect).kind
}

/// The OS errno of the caller's last failed connect, or `0`.
#[no_mangle]
pub extern "C" fn hew_tls_connect_errno() -> i64 {
    parse_error_slot::get_errno(ErrorSlotKind::TlsConnect)
}

/// Whether `stream` is a live connection rather than a failed connect.
#[no_mangle]
pub extern "C" fn hew_tls_is_valid(stream: *const HewTlsStream) -> bool {
    !stream.is_null()
}

/// Borrow the active region of a `bytes` value passed by address.
///
/// # Safety
///
/// `data` is null or a live `BytesTriple` that outlives the returned slice.
pub(crate) unsafe fn bytes_view<'a>(data: *const BytesTriple) -> &'a [u8] {
    // SAFETY: the caller passes null or a live triple.
    let Some(triple) = (unsafe { data.as_ref() }) else {
        return &[];
    };
    if triple.len == 0 || triple.ptr.is_null() {
        return &[];
    }
    // SAFETY: BytesTriple invariant: ptr+offset..ptr+offset+len is readable.
    unsafe {
        std::slice::from_raw_parts(
            triple.ptr.add(triple.offset as usize).cast_const(),
            triple.len as usize,
        )
    }
}

/// Return this actor's last TLS client error.
///
/// Returns an empty string when no TLS client error has been recorded.
#[no_mangle]
pub extern "C" fn hew_tls_last_error() -> *mut HewString {
    string_from_str(&get_tls_last_error())
}

/// Return the raw OS errno of this actor's last TLS error, or `0` when none
/// was recorded.
#[no_mangle]
pub extern "C" fn hew_tls_last_errno() -> i64 {
    get_tls_last_errno()
}

/// Return the canonical `IO_ERROR_KIND_*` tag of the caller's last TLS error,
/// or `0` (`IO_ERROR_KIND_UNCLASSIFIED`) when none applies.
#[no_mangle]
pub extern "C" fn hew_tls_last_error_kind() -> i32 {
    get_tls_last_error_kind()
}

/// Write `data` to the TLS stream.
///
/// Returns the number of bytes written, or −1 on error.
/// After `hew_tls_attach_native`, this function retains write access via the
/// independent `write_io` half and does not block behind the active-mode reader.
///
/// The handshake completed in `hew_tls_connect`, so a write only encrypts
/// application data; the connect's `io_ms` bounds it.
///
/// # Safety
///
/// * `stream` must be a valid pointer returned by [`hew_tls_connect`].
/// * `data` and `data_len` must describe a valid byte buffer.
/// * `out_status` must be a valid pointer to writable status storage.
pub unsafe extern "C" fn hew_tls_write(
    stream: *mut HewTlsStream,
    data: *const u8,
    data_len: usize,
    out_status: *mut c_int,
) -> c_int {
    if !write_out_status(out_status, TLS_STATUS_IO_ERROR) {
        set_tls_last_error("hew_tls_write: invalid status buffer");
        return -1;
    }
    if stream.is_null() {
        set_tls_last_error("hew_tls_write: invalid stream");
        return -1;
    }
    if data.is_null() && data_len > 0 {
        set_tls_last_error("hew_tls_write: invalid data buffer");
        return -1;
    }
    // SAFETY: `stream` is a valid HewTlsStream pointer per caller contract.
    let s = unsafe { &*stream };
    // SAFETY: `data` is valid for `data_len` bytes per caller contract.
    let buf = if data_len == 0 {
        &[]
    } else {
        // SAFETY: caller guarantees `data` points to `data_len` readable bytes.
        unsafe { std::slice::from_raw_parts(data, data_len) }
    };
    let result = write_tls_shared(&s.inner, buf, None);
    let _ = write_out_status(out_status, result.status);
    result.written
}

/// Read up to `size` bytes from the TLS stream.
///
/// Returns an owning, refcount-1 `BytesTriple` containing the bytes read, or
/// an empty/null triple on EOF or error — the Hew drop spine releases the
/// buffer via `hew_bytes_drop`, which is a no-op on a null triple. `out_status`
/// receives `0` for success or orderly EOF, `1` for retryable would-block/timeout
/// conditions, `2` for TLS alert/protocol failures, and `3` for I/O failures.
///
/// After `hew_tls_attach_native` this function should not be called — the reader
/// thread owns read access on `read_io`.
///
/// # Safety
///
/// `stream` must be a valid pointer returned by [`hew_tls_connect`].
/// `out_status` must be a valid pointer to writable status storage.
pub unsafe extern "C" fn hew_tls_read(
    stream: *mut HewTlsStream,
    size: c_int,
    out_status: *mut c_int,
) -> BytesTriple {
    if !write_out_status(out_status, TLS_STATUS_IO_ERROR) {
        set_tls_last_error("hew_tls_read: invalid status buffer");
        return empty_bytes_triple();
    }
    if stream.is_null() {
        set_tls_last_error("hew_tls_read: invalid stream");
        return empty_bytes_triple();
    }
    // SAFETY: `stream` is a valid HewTlsStream pointer per caller contract.
    let s = unsafe { &*stream };
    let result = read_tls_shared(&s.inner, caller_read_size(size), None);
    let _ = write_out_status(out_status, result.status);
    result.data
}

fn closed_io_error() -> io::Error {
    io::Error::new(io::ErrorKind::NotConnected, "stream is closed")
}

fn check_cancelled(
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
) -> io::Result<()> {
    if cancellation.is_some_and(|c| c.is_cancelled()) {
        return Err(io::ErrorKind::WouldBlock.into());
    }
    Ok(())
}

fn check_deadline(deadline: Option<Instant>) -> io::Result<()> {
    if deadline.is_some_and(|dl| dl.saturating_duration_since(Instant::now()).is_zero()) {
        return Err(io::ErrorKind::TimedOut.into());
    }
    Ok(())
}

fn min_deadline(a: Option<Instant>, b: Option<Instant>) -> Option<Instant> {
    match (a, b) {
        (Some(a), Some(b)) => Some(a.min(b)),
        (a, b) => a.or(b),
    }
}

/// Drain every queued TLS record from `conn` into `out` (in-memory only).
fn drain_conn_writes(conn: &mut rustls::ClientConnection, out: &mut Vec<u8>) -> io::Result<()> {
    while conn.wants_write() {
        if conn.write_tls(out)? == 0 {
            break;
        }
    }
    Ok(())
}

/// Opportunistically flush queued TLS output (handshake flights, post-handshake
/// responses, or stranded partial-write ciphertext) through the write half
/// without blocking behind an active writer or holding `conn` across socket I/O.
///
/// Returns `Ok(true)` if `write_io` was acquired and flushed, or `Ok(false)` if
/// another writer already holds `write_io` (and is therefore already draining
/// outbound ciphertext).
///
/// Lock order: `write_io` (`try_lock`) -> `conn`.
fn try_flush_tls_writes(
    inner: &TlsShared,
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
    caller_deadline: Option<Instant>,
) -> io::Result<bool> {
    let mut write_guard = match inner.write_io.try_lock() {
        Ok(guard) => guard,
        Err(std::sync::TryLockError::WouldBlock) => return Ok(false),
        Err(std::sync::TryLockError::Poisoned(poisoned)) => poisoned.into_inner(),
    };
    let Some(write_half) = write_guard.as_mut() else {
        return Err(closed_io_error());
    };
    let deadline = min_deadline(
        caller_deadline,
        write_half
            .sock
            .write_timeout_config()
            .map(|timeout| Instant::now() + timeout),
    );
    write_half.sock.set_cancellation(cancellation.cloned());
    let result = flush_tls_writes_locked(inner, write_half, deadline);
    write_half.sock.set_cancellation(None);
    result.map(|()| true)
}

fn flush_tls_writes_locked(
    inner: &TlsShared,
    write_half: &mut WriteHalf,
    deadline: Option<Instant>,
) -> io::Result<()> {
    write_half.flush_pending(inner, deadline)?;
    {
        let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
        let Some(conn) = conn_guard.as_mut() else {
            return Err(closed_io_error());
        };
        let drain_res = drain_conn_writes(conn, &mut write_half.pending);
        write_half.sync_pending_flag(inner);
        drain_res?;
    }
    write_half.flush_pending(inner, deadline)?;
    write_half.sock.flush()
}

/// Best-effort bounded flush of a fatal TLS alert without blocking behind an
/// in-flight writer or stalling on a full kernel send buffer.
///
/// Lock order: `write_io` (`try_lock`) -> `conn`.
fn try_flush_tls_alert(inner: &TlsShared) {
    const ALERT_FLUSH_TIMEOUT: Duration = Duration::from_millis(50);

    let Ok(mut write_guard) = inner.write_io.try_lock() else {
        return;
    };
    let Some(write_half) = write_guard.as_mut() else {
        return;
    };
    {
        let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
        let Some(conn) = conn_guard.as_mut() else {
            return;
        };
        let _ = drain_conn_writes(conn, &mut write_half.pending);
        write_half.sync_pending_flag(inner);
    }
    if write_half.has_pending() {
        let deadline = Some(Instant::now() + ALERT_FLUSH_TIMEOUT);
        let _ = write_half.flush_pending(inner, deadline);
    }
}

/// Read decrypted plaintext into `buf` without holding `conn` across blocking
/// socket syscalls.
///
/// Lock order: fast-path `conn` alone; slow path `read_io` -> `write_io` -> `conn`.
fn read_from_tls(
    inner: &TlsShared,
    buf: &mut [u8],
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
) -> io::Result<usize> {
    if buf.is_empty() {
        return Ok(0);
    }
    check_cancelled(cancellation)?;

    // Fast path: return already-decrypted plaintext (or clean close_notify EOF)
    // without waiting on `read_io` or touching the socket.
    {
        let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
        let Some(conn) = conn_guard.as_mut() else {
            return Err(closed_io_error());
        };
        match conn.reader().read(buf) {
            Ok(n) => return Ok(n),
            Err(err) if err.kind() == io::ErrorKind::WouldBlock => {}
            Err(err) => return Err(err),
        }
    }

    let mut read_guard = inner.read_io.lock().unwrap_or_else(PoisonError::into_inner);
    check_cancelled(cancellation)?;
    let Some(read_half) = read_guard.as_mut() else {
        return Err(closed_io_error());
    };
    let deadline = read_half
        .sock
        .read_timeout_config()
        .map(|timeout| Instant::now() + timeout);
    read_half.sock.set_cancellation(cancellation.cloned());
    let result = read_from_tls_locked(inner, read_half, buf, cancellation, deadline);
    read_half.sock.set_cancellation(None);
    result
}

enum ReadStep {
    Ready(io::Result<usize>),
    FlushThenReturn(usize),
    FlushAlertAndFail(io::Error),
    FlushThenContinue { wants_read: bool },
    NeedMoreWireBytes,
}

/// Feed buffered wire ciphertext from `read_half` into `conn` without doing
/// socket I/O, returning the next action to perform outside the `conn` lock.
fn advance_tls_read(
    inner: &TlsShared,
    conn: &mut rustls::ClientConnection,
    read_half: &mut ReadHalf,
    buf: &mut [u8],
) -> ReadStep {
    match conn.reader().read(buf) {
        Ok(n) => return ReadStep::Ready(Ok(n)),
        Err(err) if err.kind() != io::ErrorKind::WouldBlock => return ReadStep::Ready(Err(err)),
        Err(_) => {}
    }

    let mut tls_err: Option<io::Error> = None;
    while read_half.pos < read_half.len && conn.wants_read() {
        let mut slice = &read_half.buf[read_half.pos..read_half.len];
        match conn.read_tls(&mut slice) {
            Ok(0) => break,
            Ok(consumed) => {
                read_half.pos += consumed;
                match conn.process_new_packets() {
                    Ok(io_state) => {
                        // Stop feeding once plaintext or close_notify is ready so
                        // coalesced records do not overflow `received_plaintext`.
                        if io_state.plaintext_bytes_to_read() > 0 || io_state.peer_has_closed() {
                            break;
                        }
                    }
                    Err(err) => {
                        tls_err = Some(io::Error::new(io::ErrorKind::InvalidData, err));
                        break;
                    }
                }
            }
            Err(err) => {
                tls_err = Some(err);
                break;
            }
        }
    }
    if read_half.pos == read_half.len {
        read_half.pos = 0;
        read_half.len = 0;
    }

    if let Some(err) = tls_err {
        return if conn.wants_write() {
            ReadStep::FlushAlertAndFail(err)
        } else {
            ReadStep::Ready(Err(err))
        };
    }

    match conn.reader().read(buf) {
        Ok(n) if conn.wants_write() => ReadStep::FlushThenReturn(n),
        Ok(n) => ReadStep::Ready(Ok(n)),
        Err(err) if err.kind() != io::ErrorKind::WouldBlock => ReadStep::Ready(Err(err)),
        Err(_) if conn.wants_write() || inner.has_pending_write.load(Ordering::Acquire) => {
            ReadStep::FlushThenContinue {
                wants_read: conn.wants_read(),
            }
        }
        Err(_) if conn.wants_read() => ReadStep::NeedMoreWireBytes,
        Err(_) => ReadStep::Ready(conn.writer().flush().map(|()| 0)),
    }
}

fn read_from_tls_locked(
    inner: &TlsShared,
    read_half: &mut ReadHalf,
    buf: &mut [u8],
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
    deadline: Option<Instant>,
) -> io::Result<usize> {
    loop {
        let step = {
            let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
            let Some(conn) = conn_guard.as_mut() else {
                return Err(closed_io_error());
            };
            advance_tls_read(inner, conn, read_half, buf)
        };

        match step {
            ReadStep::Ready(result) => return result,
            ReadStep::FlushThenReturn(n) => {
                // Best-effort flush of post-handshake responses (e.g. KeyUpdate)
                // without discarding plaintext already decrypted into `buf`.
                let _ = try_flush_tls_writes(inner, cancellation, deadline);
                return Ok(n);
            }
            ReadStep::FlushAlertAndFail(err) => {
                // Send any queued fatal alert best-effort without masking `err`.
                try_flush_tls_alert(inner);
                return Err(err);
            }
            ReadStep::FlushThenContinue { wants_read } => {
                if try_flush_tls_writes(inner, cancellation, deadline)? {
                    continue;
                }
                if !wants_read {
                    check_cancelled(cancellation)?;
                    check_deadline(deadline)?;
                    std::thread::yield_now();
                    continue;
                }
                // An active writer already holds `write_io` and is flushing
                // outbound ciphertext; proceed directly to read inbound bytes.
                read_wire_bytes(inner, read_half, cancellation, deadline)?;
            }
            ReadStep::NeedMoreWireBytes => {
                read_wire_bytes(inner, read_half, cancellation, deadline)?;
            }
        }
    }
}

fn read_wire_bytes(
    inner: &TlsShared,
    read_half: &mut ReadHalf,
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
    deadline: Option<Instant>,
) -> io::Result<()> {
    if inner.closed.load(Ordering::Acquire) {
        return Err(closed_io_error());
    }
    check_cancelled(cancellation)?;
    check_deadline(deadline)?;
    read_half.ensure_buf();
    match read_half
        .sock
        .read_with_deadline(&mut read_half.buf, deadline)
    {
        Ok(0) => {
            let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
            let Some(conn) = conn_guard.as_mut() else {
                return Err(closed_io_error());
            };
            let _ = conn.read_tls(&mut &[][..]);
            if let Err(err) = conn.process_new_packets() {
                let wants_write = conn.wants_write();
                drop(conn_guard);
                if wants_write {
                    try_flush_tls_alert(inner);
                }
                return Err(io::Error::new(io::ErrorKind::InvalidData, err));
            }
            Ok(())
        }
        Ok(n) => {
            read_half.pos = 0;
            read_half.len = n;
            Ok(())
        }
        Err(err) if err.kind() == io::ErrorKind::Interrupted => Ok(()),
        Err(err) => Err(err),
    }
}

struct SharedTlsReader<'a> {
    inner: &'a TlsShared,
    cancellation: Option<&'a Arc<hew_runtime::async_io::library::SocketCancellation>>,
}

impl Read for SharedTlsReader<'_> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        read_from_tls(self.inner, buf, self.cancellation)
    }
}

enum WriteError {
    Closed,
    Io(io::Error),
}

/// Convert a socket/cancellation error after `offset` plaintext bytes were
/// already encrypted into the TLS stream: retryable errors report partial
/// progress (`Ok(offset)`) so retries never duplicate encrypted application data.
fn finish_write_result(offset: usize, err: io::Error) -> Result<usize, WriteError> {
    if offset > 0
        && matches!(
            err.kind(),
            io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut
        )
    {
        return Ok(offset);
    }
    Err(WriteError::Io(err))
}

/// Encrypt and send `data` through the write half without holding `conn` across
/// blocking socket syscalls.
///
/// Lock order: `write_io` -> `conn`. Holding `write_io` across encrypt+drain
/// and socket send preserves strict TLS record sequence-number ordering across
/// concurrent writers.
fn write_to_tls(
    inner: &TlsShared,
    data: &[u8],
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
) -> Result<usize, WriteError> {
    check_cancelled(cancellation).map_err(WriteError::Io)?;
    let mut write_guard = inner
        .write_io
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    if inner.closed.load(Ordering::Acquire) {
        return Err(WriteError::Closed);
    }
    // Re-check cancellation after acquiring `write_io` so a writer cancelled
    // while queued never encrypts abandoned plaintext into `conn`.
    check_cancelled(cancellation).map_err(WriteError::Io)?;
    let Some(write_half) = write_guard.as_mut() else {
        return Err(WriteError::Closed);
    };
    let deadline = write_half
        .sock
        .write_timeout_config()
        .map(|timeout| Instant::now() + timeout);
    write_half.sock.set_cancellation(cancellation.cloned());
    let result = write_to_tls_locked(inner, write_half, data, cancellation, deadline);
    write_half.sock.set_cancellation(None);
    result
}

/// Encrypt the next chunk of `data[offset..]` into `write_half.pending` under
/// `conn`, keeping `has_pending_write` updated.
fn encrypt_next_write_chunk(
    inner: &TlsShared,
    write_half: &mut WriteHalf,
    data: &[u8],
    offset: &mut usize,
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
    deadline: Option<Instant>,
) -> Result<bool, WriteError> {
    let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
    if inner.closed.load(Ordering::Acquire) {
        return Err(WriteError::Closed);
    }
    let Some(conn) = conn_guard.as_mut() else {
        return Err(WriteError::Closed);
    };
    // Drain any queued protocol records (e.g. KeyUpdate) before encrypting new
    // application data so records stay in strict order and rustls's internal
    // buffer has full headroom.
    if let Err(err) = drain_conn_writes(conn, &mut write_half.pending) {
        write_half.sync_pending_flag(inner);
        return Err(WriteError::Io(err));
    }
    if *offset < data.len() {
        // Re-check cancellation and deadline after acquiring `conn` so a
        // cancellation arriving while waiting for `conn` never encrypts
        // abandoned plaintext.
        if let Err(err) = check_cancelled(cancellation).and_then(|()| check_deadline(deadline)) {
            write_half.sync_pending_flag(inner);
            return Err(WriteError::Io(err));
        }
        let written = conn.writer().write(&data[*offset..]);
        match written {
            Ok(0) => {
                write_half.sync_pending_flag(inner);
                return Err(WriteError::Io(io::Error::new(
                    io::ErrorKind::WriteZero,
                    "TLS writer accepted zero bytes",
                )));
            }
            Ok(n) => {
                *offset += n;
                let drain_res = drain_conn_writes(conn, &mut write_half.pending);
                write_half.sync_pending_flag(inner);
                drain_res.map_err(WriteError::Io)?;
            }
            Err(err) => {
                write_half.sync_pending_flag(inner);
                return Err(WriteError::Io(err));
            }
        }
    } else {
        write_half.sync_pending_flag(inner);
        // Report any fatal TLS error encountered on the receive path.
        conn.writer().flush().map_err(WriteError::Io)?;
    }
    Ok(*offset >= data.len() && !conn.wants_write())
}

fn write_to_tls_locked(
    inner: &TlsShared,
    write_half: &mut WriteHalf,
    data: &[u8],
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
    deadline: Option<Instant>,
) -> Result<usize, WriteError> {
    let target_len = data.len().min(c_int::MAX as usize);
    let data = &data[..target_len];
    let mut offset = 0;

    loop {
        if let Err(err) = check_cancelled(cancellation) {
            return finish_write_result(offset, err);
        }
        if let Err(err) = write_half.flush_pending(inner, deadline) {
            return finish_write_result(offset, err);
        }

        if offset < data.len() {
            if let Err(err) = check_cancelled(cancellation) {
                return finish_write_result(offset, err);
            }
            if let Err(err) = check_deadline(deadline) {
                return finish_write_result(offset, err);
            }
        }

        let done = match encrypt_next_write_chunk(
            inner,
            write_half,
            data,
            &mut offset,
            cancellation,
            deadline,
        ) {
            Ok(done) => done,
            Err(WriteError::Closed) => {
                return if offset > 0 {
                    Ok(offset)
                } else {
                    Err(WriteError::Closed)
                };
            }
            Err(WriteError::Io(err)) => return finish_write_result(offset, err),
        };

        if let Err(err) = write_half.flush_pending(inner, deadline) {
            return finish_write_result(offset, err);
        }

        if done {
            if let Err(err) = write_half.sock.flush() {
                return finish_write_result(offset, err);
            }
            return Ok(offset);
        }
    }
}

/// Best-effort flush of pending ciphertext and TLS `close_notify` before
/// tearing down the socket.
///
/// Uses `try_lock` so close never stalls behind an in-flight writer, and caps
/// the send deadline so a full kernel send buffer cannot hang teardown.
fn try_send_close_notify(inner: &TlsShared) {
    const CLOSE_NOTIFY_TIMEOUT: Duration = Duration::from_millis(250);

    let Ok(mut write_guard) = inner.write_io.try_lock() else {
        return;
    };
    let Some(write_half) = write_guard.as_mut() else {
        return;
    };
    {
        let mut conn_guard = inner.conn.lock().unwrap_or_else(PoisonError::into_inner);
        let Some(conn) = conn_guard.as_mut() else {
            return;
        };
        if conn.is_handshaking() {
            return;
        }
        conn.send_close_notify();
        let _ = drain_conn_writes(conn, &mut write_half.pending);
        write_half.sync_pending_flag(inner);
    }
    if write_half.has_pending() {
        let deadline = Some(Instant::now() + CLOSE_NOTIFY_TIMEOUT);
        let _ = write_half.flush_pending(inner, deadline);
    }
}

/// Drain already-queued inbound bytes (such as TLS 1.3 `NewSessionTicket`
/// records) before dropping the socket so Linux does not emit a TCP RST that
/// truncates recently sent outbound data.
///
/// Returns `true` if `read_io` was idle (draining completed or skipped because
/// already cleared), or `false` if another caller currently holds `read_io`.
fn drain_inbound_on_close(inner: &TlsShared) -> bool {
    const CLOSE_DRAIN_POLL: Duration = Duration::from_millis(10);
    const CLOSE_DRAIN_DEADLINE: Duration = Duration::from_millis(50);
    const CLOSE_DRAIN_MAX_BYTES: usize = 64 * 1024;

    let Ok(mut read_guard) = inner.read_io.try_lock() else {
        return false;
    };
    let Some(read_half) = read_guard.as_mut() else {
        return true;
    };
    let deadline = Instant::now() + CLOSE_DRAIN_DEADLINE;
    let mut drained = 0usize;
    let mut scratch = [0u8; 4096];
    while drained < CLOSE_DRAIN_MAX_BYTES {
        let left = deadline.saturating_duration_since(Instant::now());
        if left.is_zero() {
            break;
        }
        let step_deadline = Instant::now() + left.min(CLOSE_DRAIN_POLL);
        match read_half
            .sock
            .read_with_deadline(&mut scratch, Some(step_deadline))
        {
            Ok(0) => break,
            Ok(n) => drained += n,
            Err(err) if err.kind() == io::ErrorKind::Interrupted => {}
            Err(_) => break,
        }
    }
    true
}

/// The most of a `size`-byte read the calling reader takes; its account is
/// charged for the bytes it receives.
fn caller_read_size(size: c_int) -> c_int {
    let Ok(requested) = usize::try_from(size) else {
        return size;
    };
    let limit = hew_runtime::owned_value_budget::read_limit(
        hew_runtime::owned_value_budget::current_owner().as_ref(),
        requested.min(READ_BUFFER_SIZE),
    );
    c_int::try_from(limit).unwrap_or(size)
}

fn read_tls_shared(
    inner: &TlsShared,
    size: c_int,
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
) -> HewTlsReadResult {
    if inner.closed.load(Ordering::Acquire) {
        set_tls_last_error_full(
            0,
            hew_runtime::stream_error::IO_ERROR_KIND_CONNECTION_CLOSED,
            "hew_tls_read: stream is closed",
        );
        return HewTlsReadResult {
            data: empty_bytes_triple(),
            status: TLS_STATUS_IO_ERROR,
        };
    }
    let mut reader = SharedTlsReader {
        inner,
        cancellation,
    };
    read_tls_vec(&mut reader, size)
}

fn write_tls_shared(
    inner: &TlsShared,
    data: &[u8],
    cancellation: Option<&Arc<hew_runtime::async_io::library::SocketCancellation>>,
) -> HewTlsWriteResult {
    if inner.closed.load(Ordering::Acquire) {
        set_tls_last_error_full(
            0,
            hew_runtime::stream_error::IO_ERROR_KIND_CONNECTION_CLOSED,
            "hew_tls_write: stream is closed",
        );
        return HewTlsWriteResult {
            written: -1,
            status: TLS_STATUS_IO_ERROR,
        };
    }
    match write_to_tls(inner, data, cancellation) {
        Ok(written) => {
            clear_tls_last_error();
            HewTlsWriteResult {
                written: c_int::try_from(written).unwrap_or(c_int::MAX),
                status: TLS_STATUS_SUCCESS,
            }
        }
        Err(WriteError::Closed) => {
            set_tls_last_error_full(
                0,
                hew_runtime::stream_error::IO_ERROR_KIND_CONNECTION_CLOSED,
                "hew_tls_write: stream is closed",
            );
            HewTlsWriteResult {
                written: -1,
                status: TLS_STATUS_IO_ERROR,
            }
        }
        Err(WriteError::Io(err)) => {
            let (status, message) = classify_tls_error("hew_tls_write", &err);
            set_tls_last_error_from_io(&err, message);
            HewTlsWriteResult {
                written: -1,
                status,
            }
        }
    }
}

/// Hew-facing bridge that packages `hew_tls_write` status into a repr(C) struct
/// because Hew source cannot observe raw out-parameters directly.
///
/// # Safety
///
/// `stream` must be a valid pointer returned by [`hew_tls_connect`].
/// `data` must be a valid non-null pointer to a `BytesTriple` whose active
/// region `[offset, offset + len)` is readable.
/// (codegen passes the alloca address of the
/// Hew `bytes` argument; the previous `(*const u8, usize)` pair ignored
/// `offset`, which is incorrect for bytes slices with a non-zero offset.)
#[no_mangle]
pub unsafe extern "C" fn hew_tls_write_result(
    stream: *mut HewTlsStream,
    data: *const BytesTriple,
) -> HewTlsWriteResult {
    if data.is_null() {
        return HewTlsWriteResult {
            written: -1,
            status: TLS_STATUS_IO_ERROR,
        };
    }
    // SAFETY: caller guarantees `data` points to a valid BytesTriple.
    let buffer = unsafe { bytes_view(data) };
    let (data_ptr, data_len) = (buffer.as_ptr(), buffer.len());
    let mut status = TLS_STATUS_IO_ERROR;
    // SAFETY: data_ptr is valid for data_len bytes (or null when data_len==0).
    let written = unsafe { hew_tls_write(stream, data_ptr, data_len, &raw mut status) };
    HewTlsWriteResult { written, status }
}

/// Hew-facing bridge that packages `hew_tls_read` status into a repr(C) struct
/// because Hew source cannot observe raw out-parameters directly.
///
/// # Safety
///
/// `stream` and `size` must satisfy the same requirements as [`hew_tls_read`].
#[no_mangle]
pub unsafe extern "C" fn hew_tls_read_result(
    stream: *mut HewTlsStream,
    size: c_int,
) -> HewTlsReadResult {
    let mut status = TLS_STATUS_IO_ERROR;
    // SAFETY: this bridge forwards the exact caller-provided arguments to
    // `hew_tls_read` and supplies valid local storage for `out_status`.
    let data = unsafe { hew_tls_read(stream, size, &raw mut status) };
    HewTlsReadResult { data, status }
}

/// Take the reader join handle out of the shared state, if one was attached.
fn take_tls_reader(inner: &TlsShared) -> Option<JoinHandle<()>> {
    inner
        .reader
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .take()
}

/// Close the TLS connection and free the stream handle.
///
/// Sets the `closed` flag, sends a best-effort TLS `close_notify`, half-closes
/// the outbound direction (or shuts down both halves when an attached reader
/// must be woken), drains already-queued inbound bytes (such as TLS 1.3
/// `NewSessionTicket` records) to avoid a TCP RST on drop, and joins any
/// attached reader before returning.
///
/// # Safety
///
/// `stream` must be a valid pointer returned by [`hew_tls_connect`],
/// and must not be used after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_tls_close(stream: *mut HewTlsStream) {
    if stream.is_null() {
        return;
    }
    // SAFETY: `stream` was allocated by Box::into_raw in hew_tls_connect.
    let s = unsafe { Box::from_raw(stream) };
    s.inner.closed.store(true, Ordering::Release);
    // Clone the Arc first so the reader handle and stream guards outlive `s`.
    let inner = Arc::clone(&s.inner);
    drop(s);
    let reader = take_tls_reader(&inner);
    // Flush any remaining ciphertext and send a best-effort TLS close_notify.
    try_send_close_notify(&inner);
    if let Some(socket) = &inner.shutdown {
        let how = if reader.is_some() {
            // Wake an attached reader blocked on `read_io` before joining it.
            std::net::Shutdown::Both
        } else {
            // Half-close outbound FIN first so queued inbound bytes can be
            // drained without triggering a TCP RST that truncates peer reads.
            std::net::Shutdown::Write
        };
        let _ = socket.shutdown(how);
    }
    if let Some(join) = reader {
        // The reader drops all inner halves before storing `reader_exited`.
        let _ = join.join();
    } else {
        if !drain_inbound_on_close(&inner) {
            if let Some(socket) = &inner.shutdown {
                let _ = socket.shutdown(std::net::Shutdown::Both);
            }
        }
        inner.clear_io();
    }
}

// ── TLS Attach (Erlang-style active mode) ────────────────────────────────────
//
// `hew_tls_attach_native` transfers read ownership to a background OS thread that
// reads decrypted TLS bytes and delivers them as actor messages (`on_data`).
// The caller retains write access through the outer pointer (write goes through
// the stream mutex, same as before attach). This is the Erlang active-mode
// pattern, mirroring `hew_ws_attach_native`.

/// Read timeout for the background TLS reader thread. Short enough that the
/// reader detects actor death and closure quickly; long enough to avoid
/// spinning on a quiet connection.
///
/// WHY: `rustls::StreamOwned::read` blocks until data arrives or the connection
/// is closed. We set a read timeout on the underlying TCP socket so the reader
/// can poll the closed flag and actor liveness between reads.
const TLS_READER_TIMEOUT: std::time::Duration = std::time::Duration::from_millis(250);

#[cfg(test)]
std::thread_local! {
    /// Deterministic one-shot failure at the synchronous attach setup seam.
    ///
    /// Thread-local scope keeps parallel tests from stealing the injection.
    static FAIL_NEXT_TLS_ATTACH_SETUP: std::cell::Cell<bool> = const {
        std::cell::Cell::new(false)
    };
}

#[cfg(test)]
fn fail_next_tls_attach_setup() {
    FAIL_NEXT_TLS_ATTACH_SETUP.with(|fail| fail.set(true));
}

fn prepare_tls_attach_reader(inner: &TlsShared) -> Result<(), String> {
    #[cfg(test)]
    if FAIL_NEXT_TLS_ATTACH_SETUP.with(std::cell::Cell::take) {
        return Err("tls.attach: failed to set read timeout: injected failure".to_owned());
    }

    let mut guard = inner.read_io.lock().unwrap_or_else(PoisonError::into_inner);
    let Some(read_half) = guard.as_mut() else {
        return Err("tls.attach: connection already closed".to_owned());
    };
    read_half
        .sock
        .set_read_timeout(Some(TLS_READER_TIMEOUT))
        .map_err(|err| format!("tls.attach: failed to set read timeout: {err}"))
}

fn run_tls_attach_reader(inner: &TlsInner, delivery: &NativeAttachment) {
    let mut buf = vec![0u8; READ_BUFFER_SIZE];
    let mut notify_close = false;

    loop {
        if inner.closed.load(Ordering::Acquire) {
            break;
        }
        if !delivery.is_alive() {
            break;
        }

        let limit = delivery.read_limit(buf.len());
        let read_result = read_from_tls(inner, &mut buf[..limit], None);

        match read_result {
            Ok(0) => {
                // Orderly EOF — notify close and stop.
                notify_close = true;
                break;
            }
            Ok(n) => {
                if inner.closed.load(Ordering::Acquire) {
                    break;
                }
                if delivery.deliver(&buf[..n]) != 0 {
                    notify_close = true;
                    break;
                }
            }
            Err(err)
                if err.kind() == io::ErrorKind::WouldBlock
                    || err.kind() == io::ErrorKind::TimedOut =>
            {
                // Read timeout expired — loop to re-check flags.
                // (no explicit `continue` needed — this is the last arm)
            }
            Err(err) => {
                if !inner.closed.load(Ordering::Acquire) {
                    let (_, message) = classify_tls_error("tls.attach", &err);
                    set_tls_last_error_from_io(&err, message);
                    notify_close = true;
                }
                break;
            }
        }
    }

    if notify_close && delivery.is_alive() {
        let _ = delivery.closed();
    }

    // Drop both socket halves and TLS state on reader exit.
    // `hew_tls_close` does not re-acquire these locks when a reader was
    // attached (it relies on this teardown before `reader_exited` is stored).
    inner.clear_io();

    // Signal that the reader has fully exited. This is the last write the
    // reader performs; `hew_tls_close` calls `join.join()` before returning,
    // so the join's happens-before guarantees this store is visible (Acquire)
    // the instant `hew_tls_close` returns — but ONLY if `join.join()` was
    // called (not `drop(join)`). The test asserts this flag immediately after
    // `hew_tls_close` to prove the join happened.
    inner.reader_exited.store(true, Ordering::Release);
}

/// Attach borrowed TLS read authority to generated native actor adapters.
/// Outbound writes and explicit close remain available to the caller.
///
/// # Safety
/// `stream` is live; callbacks match the destination's protocol.
#[no_mangle]
pub unsafe extern "C" fn hew_tls_attach_native(
    stream: *mut HewTlsStream,
    token: NativeActorToken,
    data: AttachCallback,
    close: AttachCallback,
) -> i32 {
    // SAFETY: the caller supplies a live stream, or null for refusal.
    let Some(stream) = (unsafe { stream.as_ref() }) else {
        set_tls_last_error("tls.attach: null stream");
        return -1;
    };
    // SAFETY: callers supply the generated adapters for this native destination.
    let Some(target) = (unsafe { NativeAttachment::new(token, data, close) }) else {
        set_tls_last_error("tls.attach: destination is closed");
        return -1;
    };
    let mut reader = stream
        .inner
        .reader
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    if reader.is_some() {
        set_tls_last_error("tls.attach: reader already attached");
        return -1;
    }
    if let Err(detail) = prepare_tls_attach_reader(&stream.inner) {
        set_tls_last_error(detail);
        return -1;
    }
    let inner = Arc::clone(&stream.inner);
    let source = hew_runtime::shutdown::HostSource::register();
    match std::thread::Builder::new()
        .name("hew-tls-attach-reader".to_owned())
        .spawn(move || {
            run_tls_attach_reader(&inner, &target);
            drop(source);
        }) {
        Ok(join) => {
            *reader = Some(join);
            clear_tls_last_error();
            0
        }
        Err(error) => {
            set_tls_last_error(format!("tls.attach: failed to spawn reader: {error}"));
            -1
        }
    }
}
#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::net_error_slot_test_support::NetErrorSlotRuntimeGuard;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;
    use hew_runtime::actor;
    use hew_runtime::bytes::{hew_bytes_clone_ref, hew_bytes_drop, hew_bytes_push};
    use rustls::pki_types::{CertificateDer, PrivateKeyDer, PrivatePkcs8KeyDer};
    use std::cell::Cell;
    use std::collections::HashMap;
    use std::io::ErrorKind;
    use std::net::TcpListener;
    use std::os::raw::c_void;
    use std::sync::atomic::AtomicU64;
    use std::sync::mpsc::{self, Receiver, Sender};
    use std::thread;

    #[derive(Debug)]
    enum MockReadAction {
        Bytes(Vec<u8>),
        Eof,
        Error(io::Error),
        Panic,
    }

    #[derive(Debug)]
    struct MockReader {
        action: MockReadAction,
        called: Cell<bool>,
    }

    impl MockReader {
        fn bytes(bytes: &[u8]) -> Self {
            Self {
                action: MockReadAction::Bytes(bytes.to_vec()),
                called: Cell::new(false),
            }
        }

        fn eof() -> Self {
            Self {
                action: MockReadAction::Eof,
                called: Cell::new(false),
            }
        }

        fn error(kind: ErrorKind, message: &'static str) -> Self {
            Self {
                action: MockReadAction::Error(io::Error::new(kind, message)),
                called: Cell::new(false),
            }
        }

        fn panic() -> Self {
            Self {
                action: MockReadAction::Panic,
                called: Cell::new(false),
            }
        }
    }

    impl Read for MockReader {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            self.called.set(true);
            match &self.action {
                MockReadAction::Bytes(bytes) => {
                    let count = bytes.len().min(buf.len());
                    buf[..count].copy_from_slice(&bytes[..count]);
                    Ok(count)
                }
                MockReadAction::Eof => Ok(0),
                MockReadAction::Error(err) => Err(io::Error::new(err.kind(), err.to_string())),
                MockReadAction::Panic => panic!("reader should not be called"),
            }
        }
    }

    /// Last-error accessor returns "" (null) with no error recorded; a
    /// non-empty result is a live managed string owner this helper releases.
    fn last_error_string() -> String {
        let ptr = hew_tls_last_error();
        // SAFETY: `ptr` is null (canonical empty) or a live managed owner
        // returned by `hew_tls_last_error`.
        let message = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: `ptr` is the owner this call just produced; releasing is a
        // no-op when it is null.
        unsafe { string_release(ptr) };
        message
    }

    fn vec_bytes(triple: &BytesTriple) -> Vec<u8> {
        if triple.len == 0 || triple.ptr.is_null() {
            return Vec::new();
        }
        // SAFETY: non-empty `BytesTriple` values produced by this module store
        // `len` readable bytes starting at `ptr + offset`.
        unsafe {
            std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
        }
        .to_vec()
    }

    fn free_vec(triple: &BytesTriple) {
        // SAFETY: non-null triples produced by this module are refcount-1
        // `hew_bytes_from_static` allocations (header-bearing, per
        // `bytes.rs::alloc_buf`). `hew_bytes_drop` is the correct release —
        // freeing `triple.ptr` with `buf_free` directly would free the wrong
        // base (the allocation header precedes `ptr`) and corrupt the heap.
        // `hew_bytes_drop` is a no-op on a null pointer.
        unsafe { hew_runtime::bytes::hew_bytes_drop(triple.ptr) };
    }

    /// A client whose reads time out: the server holds the accepted socket
    /// open, sending nothing, until the returned sender is used or dropped.
    fn timed_out_tcp_reader(
        client_timeout: Duration,
    ) -> (
        TcpStream,
        std::sync::mpsc::Sender<()>,
        thread::JoinHandle<()>,
    ) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();

        let server = thread::spawn(move || {
            let _accepted = listener.accept().unwrap();
            let _ = release_rx.recv();
        });

        let tcp = TcpStream::connect(addr).unwrap();
        tcp.set_read_timeout(Some(client_timeout)).unwrap();
        (tcp, release_tx, server)
    }

    /// Call the FFI connect with `trust`, handshake deadline and I/O timeout.
    fn connect_with_io(
        host: &str,
        port: c_int,
        trust: c_int,
        pem: &[u8],
        handshake_ms: i64,
        io_ms: i64,
    ) -> *mut HewTlsStream {
        let host = ManagedString::new(host);
        let triple = BytesTriple {
            ptr: pem.as_ptr().cast_mut(),
            offset: 0,
            len: u32::try_from(pem.len()).expect("test PEM fits u32"),
        };
        // SAFETY: `host` is live and `triple` borrows `pem` for the call.
        unsafe {
            hew_tls_connect(
                host.as_ptr(),
                port,
                trust,
                &raw const triple,
                handshake_ms,
                io_ms,
            )
        }
    }

    /// Call the FFI connect with `trust` and the given handshake deadline.
    fn connect_with(
        host: &str,
        port: c_int,
        trust: c_int,
        pem: &[u8],
        handshake_ms: i64,
    ) -> *mut HewTlsStream {
        connect_with_io(host, port, trust, pem, handshake_ms, 0)
    }

    #[test]
    fn connect_null_host_returns_null() {
        clear_tls_last_error();
        // SAFETY: null is the canonical empty managed string and null bytes.
        let ptr = unsafe { hew_tls_connect(std::ptr::null(), 443, 0, std::ptr::null(), 0, 0) };
        assert!(ptr.is_null());
        assert_eq!(last_error_string(), "tls.connect: host is empty");
        assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_INVALID_ARGUMENT);
    }

    #[test]
    fn connect_refused_reports_os_errno() {
        clear_tls_last_error();
        // Windows retries a refused loopback SYN for about two seconds before
        // reporting it, so the deadline stays well clear of that.
        let ptr = connect_with("127.0.0.1", 1, TLS_TRUST_BUNDLED, &[], 10_000);
        assert!(ptr.is_null());
        assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_OS);
        assert!(
            hew_tls_connect_errno() != 0,
            "a refused connect carries its errno"
        );
        assert!(last_error_string().starts_with("tls.connect: connect: "));
    }

    #[test]
    fn write_null_stream_returns_error() {
        let data = b"hello";
        let mut status = -1;
        // SAFETY: passing null stream is the test.
        let ret = unsafe {
            hew_tls_write(
                std::ptr::null_mut(),
                data.as_ptr(),
                data.len(),
                &raw mut status,
            )
        };
        assert_eq!(ret, -1);
        assert_eq!(status, TLS_STATUS_IO_ERROR);
    }

    #[test]
    fn read_null_stream_returns_empty() {
        let mut status = -1;
        // SAFETY: passing null stream is the test.
        let triple = unsafe { hew_tls_read(std::ptr::null_mut(), 1024, &raw mut status) };
        assert_eq!(triple.len, 0);
        assert!(triple.ptr.is_null());
        assert_eq!(status, TLS_STATUS_IO_ERROR);
    }

    #[test]
    fn close_null_stream_is_noop() {
        // SAFETY: passing null is the test.
        unsafe { hew_tls_close(std::ptr::null_mut()) };
    }

    #[test]
    fn clean_eof_and_midstream_force_close_have_distinct_statuses() {
        set_tls_last_error("stale");
        let mut reader = MockReader::eof();
        let eof = read_tls_vec(&mut reader, 32);

        assert!(reader.called.get());
        assert_eq!(eof.data.len, 0);
        assert_eq!(eof.status, TLS_STATUS_SUCCESS);
        assert!(last_error_string().is_empty());

        let mut force_closed =
            MockReader::error(ErrorKind::UnexpectedEof, "peer closed mid-stream");
        let reset = read_tls_vec(&mut force_closed, 32);

        assert_eq!(reset.data.len, 0);
        assert_eq!(reset.status, TLS_STATUS_IO_ERROR);
        assert_eq!(
            last_error_string(),
            "hew_tls_read: io error: peer closed mid-stream"
        );
    }

    #[test]
    fn read_would_block_sets_retryable_status_and_last_error() {
        clear_tls_last_error();
        let mut reader = MockReader::error(ErrorKind::WouldBlock, "try again");

        let result = read_tls_vec(&mut reader, 32);

        assert_eq!(result.data.len, 0);
        assert_eq!(result.status, TLS_STATUS_RETRYABLE);
        assert_eq!(last_error_string(), "hew_tls_read: would block");
    }

    #[test]
    fn read_socket_timeout_sets_retryable_status_and_last_error() {
        clear_tls_last_error();
        let (mut stream, release, server) = timed_out_tcp_reader(Duration::from_millis(25));

        let result = read_tls_vec(&mut stream, 32);
        drop(release);

        assert_eq!(result.data.len, 0);
        assert_eq!(result.status, TLS_STATUS_RETRYABLE);
        // macOS surfaces SO_RCVTIMEO expirations as WouldBlock; Linux commonly
        // reports TimedOut. Both must stay on the retryable status path.
        let last_error = last_error_string();
        assert!(
            last_error == "hew_tls_read: timed out" || last_error == "hew_tls_read: would block",
            "unexpected timeout classification: {last_error}"
        );
        server.join().unwrap();
    }

    #[test]
    fn classify_timed_out_as_retryable() {
        let (status, message) = classify_tls_error(
            "hew_tls_read",
            &io::Error::new(ErrorKind::TimedOut, "slow peer"),
        );

        assert_eq!(status, TLS_STATUS_RETRYABLE);
        assert_eq!(message, "hew_tls_read: timed out");
    }

    #[test]
    fn read_tls_protocol_error_sets_tls_status() {
        clear_tls_last_error();
        let mut reader = MockReader::error(ErrorKind::InvalidData, "received bad alert");

        let result = read_tls_vec(&mut reader, 32);

        assert_eq!(result.data.len, 0);
        assert_eq!(result.status, TLS_STATUS_TLS_ERROR);
        assert_eq!(
            last_error_string(),
            "hew_tls_read: tls alert/protocol error: received bad alert"
        );
    }

    #[test]
    fn read_transport_error_sets_last_error_text() {
        clear_tls_last_error();
        let mut reader = MockReader::error(ErrorKind::ConnectionReset, "connection reset");

        let result = read_tls_vec(&mut reader, 32);

        assert_eq!(result.data.len, 0);
        assert_eq!(result.status, TLS_STATUS_IO_ERROR);
        assert_eq!(
            last_error_string(),
            "hew_tls_read: io error: connection reset"
        );
    }

    #[test]
    fn zero_size_read_is_empty_but_not_eof() {
        clear_tls_last_error();
        let mut reader = MockReader::panic();

        let result = read_tls_vec(&mut reader, 0);

        assert!(!reader.called.get());
        assert_eq!(result.data.len, 0);
        assert_eq!(result.status, TLS_STATUS_SUCCESS);
        assert!(last_error_string().is_empty());
    }

    #[test]
    fn successful_non_empty_read_clears_last_error() {
        set_tls_last_error("timeout");
        let mut reader = MockReader::bytes(b"hello");

        let result = read_tls_vec(&mut reader, 32);

        assert_eq!(result.status, TLS_STATUS_SUCCESS);
        assert_eq!(vec_bytes(&result.data), b"hello");
        assert!(last_error_string().is_empty());
        free_vec(&result.data);
    }

    /// Teeth for #2392: the read producer must return an owning `BytesTriple`
    /// with the exact length and content read — not a garbage/uninitialized
    /// slot (an `> 0` length check alone would pass on that). Also confirms
    /// the EOF path returns a null triple, matching the ownership contract
    /// `hew_bytes_drop` relies on.
    #[test]
    fn read_tls_vec_owns_and_returns_exact_bytes() {
        clear_tls_last_error();
        let mut reader = MockReader::bytes(b"hello");

        let result = read_tls_vec(&mut reader, 32);

        assert_eq!(result.status, TLS_STATUS_SUCCESS);
        assert!(!result.data.ptr.is_null());
        assert_eq!(result.data.offset, 0);
        assert_eq!(result.data.len, 5);
        assert_eq!(vec_bytes(&result.data), b"hello");
        free_vec(&result.data);

        let mut eof_reader = MockReader::eof();
        let eof_result = read_tls_vec(&mut eof_reader, 32);
        assert_eq!(eof_result.status, TLS_STATUS_SUCCESS);
        assert!(eof_result.data.ptr.is_null());
        assert_eq!(eof_result.data.len, 0);
    }

    #[test]
    fn successful_write_clears_stale_error() {
        let (ca_pem, config) = ca_and_server();
        let (port, server) = serve_once(config);
        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        set_tls_last_error("old error");
        let mut status = -1;
        // SAFETY: `stream` is live and `b"hello"` is readable.
        let written = unsafe { hew_tls_write(stream, b"hello".as_ptr(), 5, &raw mut status) };
        assert_eq!((written, status), (5, TLS_STATUS_SUCCESS));
        assert!(last_error_string().is_empty());

        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };
        server.join().expect("echo server");
    }

    #[test]
    fn bundled_config_does_not_panic() {
        assert!(client_config(Trust::Bundled, KeyExchange::Any).is_ok());
    }

    #[test]
    fn connect_negative_port_returns_null() {
        clear_tls_last_error();
        let ptr = connect_with("example.com", -1, TLS_TRUST_BUNDLED, &[], 0);
        assert!(ptr.is_null());
        assert_eq!(last_error_string(), "tls.connect: invalid port -1");
        assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_INVALID_ARGUMENT);
    }

    #[test]
    fn bad_trust_pem_is_invalid_argument() {
        for pem in [
            &b"not a certificate"[..],
            b"-----BEGIN CERTIFICATE-----\n!!\n-----END CERTIFICATE-----\n",
        ] {
            clear_tls_last_error();
            let ptr = connect_with("localhost", 443, TLS_TRUST_PEM, pem, 0);
            assert!(ptr.is_null());
            assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_INVALID_ARGUMENT);
            assert!(
                last_error_string().contains("trust PEM"),
                "{}",
                last_error_string()
            );
        }
    }

    /// A CA and a `localhost` leaf it signed, with the leaf's server config.
    pub(crate) fn ca_and_server() -> (String, Arc<rustls::ServerConfig>) {
        ca_and_server_with_provider(tls_provider())
    }

    fn ca_and_server_with_provider(
        provider: Arc<rustls::crypto::CryptoProvider>,
    ) -> (String, Arc<rustls::ServerConfig>) {
        let ca_key = rcgen::KeyPair::generate().expect("CA key");
        let mut ca_params = rcgen::CertificateParams::new(Vec::<String>::new()).expect("CA params");
        ca_params.is_ca = rcgen::IsCa::Ca(rcgen::BasicConstraints::Unconstrained);
        let ca_cert = ca_params.self_signed(&ca_key).expect("CA cert");
        let issuer = rcgen::Issuer::new(ca_params, ca_key);
        let leaf_key = rcgen::KeyPair::generate().expect("leaf key");
        let leaf = rcgen::CertificateParams::new(vec!["localhost".to_string()])
            .expect("leaf params")
            .signed_by(&leaf_key, &issuer)
            .expect("leaf cert");
        let config = rustls::ServerConfig::builder_with_provider(provider)
            .with_protocol_versions(rustls::DEFAULT_VERSIONS)
            .expect("server protocol versions")
            .with_no_client_auth()
            .with_single_cert(
                vec![CertificateDer::from(leaf.der().to_vec())],
                PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(leaf_key.serialize_der())),
            )
            .expect("server cert");
        (ca_cert.pem(), Arc::new(config))
    }

    /// The `trust` integer of a connection with default options.
    const TLS_TRUST_BUNDLED: c_int = 0;

    /// A provider that has only elliptic-curve key exchanges.
    pub(crate) fn classical_provider() -> Arc<rustls::crypto::CryptoProvider> {
        use rustls::crypto::aws_lc_rs::kx_group;
        Arc::new(rustls::crypto::CryptoProvider {
            kx_groups: vec![kx_group::X25519, kx_group::SECP256R1, kx_group::SECP384R1],
            ..rustls::crypto::aws_lc_rs::default_provider()
        })
    }

    /// A server without ML-KEM, which the client and it must fail to agree with.
    pub(crate) fn serve_classical_peer() -> (u16, thread::JoinHandle<()>) {
        let (_, config) = ca_and_server_with_provider(classical_provider());
        let (port, server) = serve_refused_handshake(config);
        let server = thread::spawn(move || {
            let (tls, error) = server.join().expect("classical server");
            assert!(tls.negotiated_key_exchange_group().is_none());
            assert!(
                matches!(
                    error
                        .get_ref()
                        .and_then(|source| source.downcast_ref::<rustls::Error>()),
                    Some(rustls::Error::PeerIncompatible(
                        rustls::PeerIncompatible::NoKxGroupsInCommon
                    ))
                ),
                "expected no common key exchange: {error}"
            );
        });
        (port, server)
    }

    /// Observe the group selected by a client using its built-in trust store.
    /// The private test CA is outside that store and the client sends an alert.
    pub(crate) fn serve_untrusted_peer() -> (u16, thread::JoinHandle<rustls::NamedGroup>) {
        let (_, config) = ca_and_server();
        let (port, server) = serve_refused_handshake(config);
        let server = thread::spawn(move || {
            let (tls, error) = server.join().expect("untrusted server");
            assert!(
                matches!(
                    error
                        .get_ref()
                        .and_then(|source| source.downcast_ref::<rustls::Error>()),
                    Some(rustls::Error::AlertReceived(_))
                ),
                "expected a client TLS alert: {error}"
            );
            tls.negotiated_key_exchange_group()
                .expect("selected TLS key exchange group")
                .name()
        });
        (port, server)
    }

    /// Serve one client whose handshake must fail.
    fn serve_refused_handshake(
        config: Arc<rustls::ServerConfig>,
    ) -> (
        u16,
        thread::JoinHandle<(rustls::ServerConnection, io::Error)>,
    ) {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind TLS peer");
        let port = listener.local_addr().expect("TLS peer address").port();
        listener
            .set_nonblocking(true)
            .expect("non-blocking TLS listener");
        let server = thread::spawn(move || {
            let timeout = Duration::from_secs(5);
            let deadline = Instant::now() + timeout;
            let mut tcp = loop {
                match listener.accept() {
                    Ok((tcp, _)) => break tcp,
                    Err(error)
                        if error.kind() == ErrorKind::WouldBlock && Instant::now() < deadline =>
                    {
                        thread::sleep(Duration::from_millis(5));
                    }
                    Err(error) => panic!("accept TLS client within {timeout:?}: {error}"),
                }
            };
            tcp.set_nonblocking(false)
                .expect("blocking TLS peer socket");
            tcp.set_read_timeout(Some(timeout))
                .expect("handshake read timeout");
            tcp.set_write_timeout(Some(timeout))
                .expect("handshake write timeout");
            let mut tls = rustls::ServerConnection::new(config).expect("TLS server connection");
            let error = tls
                .complete_io(&mut tcp)
                .expect_err("the handshake must fail");
            (tls, error)
        });
        (port, server)
    }

    /// Serve one TLS connection that echoes one record back.
    fn serve_once(config: Arc<rustls::ServerConfig>) -> (c_int, thread::JoinHandle<()>) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = c_int::from(listener.local_addr().unwrap().port());
        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().unwrap();
            tcp.set_read_timeout(Some(Duration::from_secs(3))).unwrap();
            let mut tls =
                rustls::StreamOwned::new(rustls::ServerConnection::new(config).unwrap(), tcp);
            let mut buf = [0u8; 64];
            if let Ok(n) = tls.read(&mut buf) {
                let _ = tls.write_all(&buf[..n]);
                let _ = tls.flush();
            }
        });
        (port, server)
    }

    #[test]
    fn pem_trust_connects_to_a_classical_only_peer() {
        let mut provider = rustls::crypto::aws_lc_rs::default_provider();
        provider
            .kx_groups
            .retain(|group| group.name() == rustls::NamedGroup::X25519);
        let (ca_pem, config) = ca_and_server_with_provider(Arc::new(provider));
        let (port, server) = serve_once(config);
        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());
        // SAFETY: the successful connect lends a live stream until it closes below.
        let shared = unsafe { &*stream };
        {
            let inner = shared.inner.conn.lock().unwrap();
            let connection = inner.as_ref().expect("TLS stream is open");
            assert_eq!(
                connection
                    .negotiated_key_exchange_group()
                    .map(rustls::crypto::SupportedKxGroup::name),
                Some(rustls::NamedGroup::X25519),
            );
        }
        // SAFETY: releases the only owner.
        unsafe { hew_tls_close(stream) };
        server.join().expect("classical TLS server");
    }

    #[test]
    fn pem_trust_accepts_its_ca_and_completes_the_handshake() {
        let (ca_pem, config) = ca_and_server();
        let (port, server) = serve_once(config);
        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());
        // SAFETY: `stream` is live until the close below.
        let shared = unsafe { &*stream };
        {
            let conn = shared.inner.conn.lock().unwrap();
            let connection = conn.as_ref().expect("TLS stream is open");
            assert!(
                !connection.is_handshaking(),
                "connect returns after the handshake"
            );
            assert_eq!(
                connection
                    .negotiated_key_exchange_group()
                    .map(rustls::crypto::SupportedKxGroup::name),
                Some(rustls::NamedGroup::X25519MLKEM768),
            );
        }
        let mut status = -1;
        // SAFETY: `stream` is live and the buffer is valid.
        let written = unsafe { hew_tls_write(stream, b"ping".as_ptr(), 4, &raw mut status) };
        assert_eq!((written, status), (4, TLS_STATUS_SUCCESS));
        // SAFETY: as above.
        let reply = unsafe { hew_tls_read(stream, 64, &raw mut status) };
        assert_eq!(status, TLS_STATUS_SUCCESS);
        assert_eq!(vec_bytes(&reply), b"ping");
        free_vec(&reply);
        // SAFETY: releases the only owner.
        unsafe { hew_tls_close(stream) };
        server.join().unwrap();
    }

    #[test]
    fn bundled_trust_and_hostname_mismatch_are_refused() {
        let (ca_pem, config) = ca_and_server();
        for (host, trust, pem) in [
            ("localhost", TLS_TRUST_BUNDLED, &b""[..]),
            ("127.0.0.1", TLS_TRUST_PEM, ca_pem.as_bytes()),
        ] {
            let (port, server) = serve_once(Arc::clone(&config));
            let stream = connect_with(host, port, trust, pem, 3_000);
            assert!(
                stream.is_null(),
                "{host} with trust {trust} must be refused"
            );
            assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_TLS);
            assert!(
                last_error_string().contains("invalid peer certificate"),
                "{}",
                last_error_string()
            );
            server.join().unwrap();
        }
    }

    #[test]
    fn handshake_progress_does_not_renew_the_socket_budget() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let mut client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (mut peer, _) = listener.accept().unwrap();
        let mut transport = HandshakeIo {
            tcp: &mut client,
            deadline: Some(Instant::now() + Duration::from_secs(2)),
        };
        peer.write_all(b"ab").unwrap();
        transport.read_exact(&mut [0]).unwrap();
        transport.write_all(b"a").unwrap();
        transport.deadline = Some(Instant::now());
        assert_eq!(
            transport.read(&mut [0]).unwrap_err().kind(),
            io::ErrorKind::TimedOut
        );
        assert_eq!(
            transport.write(b"b").unwrap_err().kind(),
            io::ErrorKind::TimedOut
        );
        let mut byte = [0];
        client.read_exact(&mut byte).unwrap();
        assert_eq!(byte, *b"b");
    }

    #[test]
    fn handshake_deadline_bounds_a_silent_server() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = c_int::from(listener.local_addr().unwrap().port());
        let started = Instant::now();
        let stream = connect_with("localhost", port, TLS_TRUST_BUNDLED, &[], 300);
        let elapsed = started.elapsed();
        assert!(stream.is_null());
        assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_TIMED_OUT);
        assert!(elapsed >= Duration::from_millis(250), "{elapsed:?}");
        drop(listener);
    }

    #[test]
    fn write_null_data_nonzero_len_returns_error() {
        let mut status = -1;
        // SAFETY: testing null data with non-zero length.
        let ret =
            unsafe { hew_tls_write(std::ptr::null_mut(), std::ptr::null(), 10, &raw mut status) };
        assert_eq!(ret, -1);
        assert_eq!(status, TLS_STATUS_IO_ERROR);
    }

    // ── hew_tls_write_result bridge ───────────────────────────────────────────

    #[test]
    fn write_result_null_stream_returns_io_error_status() {
        clear_tls_last_error();
        let data = b"payload";
        #[allow(clippy::cast_possible_truncation, reason = "test slice fits in u32")]
        let triple = BytesTriple {
            ptr: data.as_ptr().cast_mut(),
            offset: 0,
            len: data.len() as u32,
        };
        // SAFETY: null stream is the test; triple points to valid stack data.
        let result = unsafe { hew_tls_write_result(std::ptr::null_mut(), &raw const triple) };
        assert_eq!(result.written, -1);
        assert_eq!(result.status, TLS_STATUS_IO_ERROR);
    }

    #[test]
    fn write_result_null_data_returns_io_error_status() {
        clear_tls_last_error();
        // SAFETY: null BytesTriple pointer exercises the null-data guard path.
        let result =
            unsafe { hew_tls_write_result(std::ptr::null_mut(), std::ptr::null::<BytesTriple>()) };
        assert_eq!(result.written, -1);
        assert_eq!(result.status, TLS_STATUS_IO_ERROR);
    }

    #[test]
    fn write_result_packages_status_from_underlying_call() {
        // Verify the wrapper propagates the status written by hew_tls_write
        // (not the initial TLS_STATUS_IO_ERROR sentinel) into the returned struct.
        // With a null stream, hew_tls_write sets status to TLS_STATUS_IO_ERROR and
        // returns -1; the wrapper must capture both fields.
        clear_tls_last_error();
        let data = b"check";
        let mut direct_status = 0_i32;
        // SAFETY: null stream, valid data pointer — exercising the error path.
        let direct_written = unsafe {
            hew_tls_write(
                std::ptr::null_mut(),
                data.as_ptr(),
                data.len(),
                &raw mut direct_status,
            )
        };

        clear_tls_last_error();
        #[allow(clippy::cast_possible_truncation, reason = "test slice fits in u32")]
        let triple = BytesTriple {
            ptr: data.as_ptr().cast_mut(),
            offset: 0,
            len: data.len() as u32,
        };
        // SAFETY: same data as above via the wrapper; null stream exercises error path.
        let result = unsafe { hew_tls_write_result(std::ptr::null_mut(), &raw const triple) };

        assert_eq!(result.written, direct_written);
        assert_eq!(result.status, direct_status);
    }

    // ── hew_tls_read_result bridge ────────────────────────────────────────────

    #[test]
    fn read_result_null_stream_returns_io_error_status() {
        clear_tls_last_error();
        // SAFETY: null stream is the test.
        let result = unsafe { hew_tls_read_result(std::ptr::null_mut(), 1024) };
        assert_eq!(result.data.len, 0);
        assert!(result.data.ptr.is_null());
        assert_eq!(result.status, TLS_STATUS_IO_ERROR);
    }

    #[test]
    fn read_result_packages_status_from_underlying_call() {
        // Verify the wrapper propagates the status written by hew_tls_read
        // (not the initial TLS_STATUS_IO_ERROR sentinel) into the returned struct.
        clear_tls_last_error();
        let mut direct_status = 0_i32;
        // SAFETY: null stream — exercising the error path through hew_tls_read directly.
        let _direct_vec = unsafe { hew_tls_read(std::ptr::null_mut(), 64, &raw mut direct_status) };

        clear_tls_last_error();
        // SAFETY: same null stream via the wrapper.
        let result = unsafe { hew_tls_read_result(std::ptr::null_mut(), 64) };

        assert_eq!(result.status, direct_status);
        assert_eq!(result.data.len, 0);
    }

    // ── hew_tls_attach null-pointer guards ───────────────────────────────────

    #[test]
    fn attach_null_stream_is_rejected() {
        // SAFETY: null stream exercises the guard path; actor pointer is
        // irrelevant because the null-stream check fires first.
        let status = unsafe { attach_tls_for_test(std::ptr::null_mut(), std::ptr::null_mut()) };
        assert_eq!(status, -1);
        assert_eq!(last_error_string(), "tls.attach: null stream");
    }

    #[test]
    fn attach_null_actor_is_noop() {
        // Construct a minimal live stream so the null-stream guard does not fire.
        let shared = Arc::new(TlsShared {
            conn: Mutex::new(None),
            read_io: Mutex::new(None),
            write_io: Mutex::new(None),
            shutdown: None,
            closed: AtomicBool::new(false),
            has_pending_write: AtomicBool::new(false),
            reader: Mutex::new(None),
            reader_exited: AtomicBool::new(false),
        });
        let boxed = Box::new(HewTlsStream {
            inner: Arc::clone(&shared),
        });
        let stream_ptr = Box::into_raw(boxed);
        // SAFETY: null actor pointer exercises the null-actor guard.
        let status = unsafe { attach_tls_for_test(stream_ptr, std::ptr::null_mut()) };
        assert_eq!(status, -1);
        assert_eq!(last_error_string(), "tls.attach: destination is closed");
        // SAFETY: we created `stream_ptr` and it was not consumed.
        unsafe { hew_tls_close(stream_ptr) };
    }

    #[test]
    fn attach_on_closed_stream_read_returns_none() {
        // Verify that after close, all connection halves yield None.
        let shared = Arc::new(TlsShared {
            conn: Mutex::new(None),
            read_io: Mutex::new(None),
            write_io: Mutex::new(None),
            shutdown: None,
            closed: AtomicBool::new(true),
            has_pending_write: AtomicBool::new(false),
            reader: Mutex::new(None),
            reader_exited: AtomicBool::new(false),
        });
        assert!(shared.conn.lock().unwrap().is_none());
        assert!(shared.read_io.lock().unwrap().is_none());
        assert!(shared.write_io.lock().unwrap().is_none());
        assert!(shared.closed.load(Ordering::Acquire));
    }

    // ── Behavioural reader loopback (real TLS round-trip + reap) ──────────────
    //
    // Exercises the `hew_tls_attach_native` reader path that the null-guard tests never
    // touch: a real rustls handshake completes, decrypted bytes arrive via
    // `on_data`, server EOF surfaces as `on_close`, and `hew_tls_close`
    // deterministically reaps the reader thread.

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum TlsActorEvent {
        Data(Vec<u8>),
        Closed,
    }

    #[repr(C)]
    #[derive(Clone, Copy)]
    struct TlsTestActorState {
        test_id: u64,
    }

    static TLS_NEXT_TEST_ID: AtomicU64 = AtomicU64::new(1);
    static TLS_ACTOR_EVENTS: OnceLock<Mutex<HashMap<u64, Sender<TlsActorEvent>>>> = OnceLock::new();

    fn tls_actor_events() -> &'static Mutex<HashMap<u64, Sender<TlsActorEvent>>> {
        TLS_ACTOR_EVENTS.get_or_init(|| Mutex::new(HashMap::new()))
    }

    fn register_tls_actor_events() -> (u64, Receiver<TlsActorEvent>) {
        let test_id = TLS_NEXT_TEST_ID.fetch_add(1, Ordering::Relaxed);
        let (tx, rx) = mpsc::channel();
        tls_actor_events()
            .lock()
            .expect("tls actor event registry poisoned")
            .insert(test_id, tx);
        (test_id, rx)
    }

    fn unregister_tls_actor_events(test_id: u64) {
        if let Some(targets) = TLS_TARGETS.get() {
            targets.lock().unwrap().retain(|_, id| *id != test_id);
        }
        tls_actor_events()
            .lock()
            .expect("tls actor event registry poisoned")
            .remove(&test_id);
    }

    fn send_tls_actor_event(test_id: u64, event: TlsActorEvent) {
        if let Some(sender) = tls_actor_events()
            .lock()
            .expect("tls actor event registry poisoned")
            .get(&test_id)
            .cloned()
        {
            let _ = sender.send(event);
        }
    }

    static TLS_TARGETS: OnceLock<Mutex<HashMap<usize, u64>>> = OnceLock::new();

    unsafe extern "C" fn tls_test_data(token: usize, data: *const u8, len: usize) -> i32 {
        let test_id = TLS_TARGETS.get().unwrap().lock().unwrap()[&token];
        // SAFETY: the attachment callback borrows exactly len bytes for this call.
        let bytes = unsafe { std::slice::from_raw_parts(data, len) }.to_vec();
        send_tls_actor_event(test_id, TlsActorEvent::Data(bytes));
        0
    }

    unsafe extern "C" fn tls_test_close(token: usize, _: *const u8, _: usize) -> i32 {
        let test_id = TLS_TARGETS.get().unwrap().lock().unwrap()[&token];
        send_tls_actor_event(test_id, TlsActorEvent::Closed);
        0
    }

    unsafe fn attach_tls_for_test(stream: *mut HewTlsStream, actor: *mut c_void) -> i32 {
        let token = if actor.is_null() {
            NativeActorToken::INVALID
        } else {
            // SAFETY: each test holds this actor live during attach.
            let actor = unsafe { &*actor.cast::<actor::HewActor>() };
            // SAFETY: this test actor was spawned with a complete POD test state.
            let state = unsafe { &*actor.state.cast::<TlsTestActorState>() };
            TLS_TARGETS
                .get_or_init(|| Mutex::new(HashMap::new()))
                .lock()
                .unwrap()
                .insert(actor.local_pid_id.as_usize(), state.test_id);
            actor.local_pid_id
        };
        // SAFETY: test callbacks borrow input correctly and both setup handles are live.
        unsafe { hew_tls_attach_native(stream, token, tls_test_data, tls_test_close) }
    }

    unsafe extern "C-unwind" fn tls_test_dispatch(
        _: *mut hew_runtime::HewExecutionContext,
        _: *mut c_void,
        _: i32,
        _: *mut c_void,
        _: usize,
        _: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    fn recv_tls_event(rx: &Receiver<TlsActorEvent>, timeout: Duration) -> TlsActorEvent {
        rx.recv_timeout(timeout)
            .unwrap_or_else(|err| panic!("expected tls actor event within {timeout:?}: {err:?}"))
    }

    /// Build a rustls `ServerConfig` from a freshly generated self-signed cert,
    /// returning the config plus the cert DER so the client can trust it.
    fn self_signed_server_pair() -> (Arc<rustls::ServerConfig>, CertificateDer<'static>) {
        let cert = rcgen::generate_simple_self_signed(vec!["localhost".into()])
            .expect("self-signed test certificate");
        let cert_der = CertificateDer::from(cert.cert);
        let key_der =
            PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(cert.signing_key.serialize_der()));
        let config = rustls::ServerConfig::builder_with_provider(tls_provider())
            .with_protocol_versions(rustls::DEFAULT_VERSIONS)
            .expect("server protocol versions")
            .with_no_client_auth()
            .with_single_cert(vec![cert_der.clone()], key_der)
            .expect("server single cert");
        (Arc::new(config), cert_der)
    }

    /// Build a client `StreamOwned` connected to `addr` that trusts `cert`.
    fn client_stream_trusting(
        addr: std::net::SocketAddr,
        cert: CertificateDer<'static>,
    ) -> rustls::StreamOwned<rustls::ClientConnection, TcpStream> {
        let mut roots = RootCertStore::empty();
        roots.add(cert).expect("trust test cert");
        let config = rustls::ClientConfig::builder_with_provider(tls_provider())
            .with_protocol_versions(rustls::DEFAULT_VERSIONS)
            .expect("client protocol versions")
            .with_root_certificates(roots)
            .with_no_client_auth();
        let server_name = ServerName::try_from("localhost").expect("server name");
        let conn = rustls::ClientConnection::new(Arc::new(config), server_name)
            .expect("client connection");
        let tcp = TcpStream::connect(addr).expect("client tcp connect");
        rustls::StreamOwned::new(conn, tcp)
    }

    fn assert_attach_setup_failure_is_fail_closed(
        stream_ptr: *mut HewTlsStream,
        actor: *mut actor::HewActor,
    ) {
        // Attach must report this setup failure rather than return success
        // with a dead published reader.
        fail_next_tls_attach_setup();
        // SAFETY: the caller keeps `stream_ptr` and `actor` live for this probe.
        let setup_failure = unsafe { attach_tls_for_test(stream_ptr, actor.cast()) };
        assert_eq!(
            setup_failure, -1,
            "fallible reader setup must complete before attach reports success"
        );
        assert_eq!(
            last_error_string(),
            "tls.attach: failed to set read timeout: injected failure"
        );
        assert_eq!(
            last_error_string(),
            "tls.attach: failed to set read timeout: injected failure",
            "reading attach detail must not consume it"
        );
        assert!(
            // SAFETY: the refused attach did not consume `stream_ptr`.
            unsafe { &*stream_ptr }
                .inner
                .reader
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .is_none(),
            "failed startup must not publish a dead reader"
        );
    }

    #[test]
    fn attach_reader_exits_after_actor_free_with_input_pending() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "tls::tests::attach_reader_exits_after_actor_free_with_input_pending",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();
                let listener = TcpListener::bind("127.0.0.1:0").unwrap();
                let address = listener.local_addr().unwrap();
                let (config, certificate) = self_signed_server_pair();
                let (release, released) = mpsc::channel();
                let server = thread::spawn(move || {
                    let (tcp, _) = listener.accept().unwrap();
                    tcp.set_write_timeout(Some(Duration::from_secs(2))).unwrap();
                    let connection = rustls::ServerConnection::new(config).unwrap();
                    let mut tls = rustls::StreamOwned::new(connection, tcp);
                    tls.write_all(b"first\0chunk").unwrap();
                    tls.flush().unwrap();
                    released.recv_timeout(Duration::from_secs(3)).unwrap();
                    let _ = tls.write_all(b"input after actor free");
                    let _ = tls.flush();
                });
                let stream =
                    HewTlsStream::from_stream(client_stream_trusting(address, certificate));
                let (test_id, events) = register_tls_actor_events();
                let state = TlsTestActorState { test_id };
                // SAFETY: the actor copies the complete POD state.
                let actor = unsafe {
                    actor::hew_actor_spawn(
                        (&raw const state).cast_mut().cast(),
                        std::mem::size_of::<TlsTestActorState>(),
                        Some(tls_test_dispatch),
                    )
                };
                // SAFETY: both handles are live for attachment setup.
                assert_eq!(unsafe { attach_tls_for_test(stream, actor.cast()) }, 0);
                assert_eq!(
                    recv_tls_event(&events, Duration::from_secs(3)),
                    TlsActorEvent::Data(b"first\0chunk".to_vec())
                );
                // SAFETY: freeing the destination while its reader exists is supported;
                // the attachment retained only its stable identity, not this allocation.
                assert_eq!(unsafe { actor::hew_actor_free(actor) }, 0);
                release.send(()).unwrap();
                let deadline = Instant::now() + Duration::from_secs(2);
                // SAFETY: this test owns the outer stream until close below.
                let inner = unsafe { Arc::clone(&(*stream).inner) };
                while !inner.reader_exited.load(Ordering::Acquire) {
                    assert!(
                        Instant::now() < deadline,
                        "reader outlived its stopped destination"
                    );
                    thread::sleep(Duration::from_millis(5));
                }
                // SAFETY: joins the reader and releases the one stream owner.
                unsafe { hew_tls_close(stream) };
                server.join().unwrap();
                unregister_tls_actor_events(test_id);
            },
        );
    }

    #[test]
    fn attach_reader_delivers_decrypted_data_and_reaps_on_close() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "tls::tests::attach_reader_delivers_decrypted_data_and_reaps_on_close",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();

                let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
                let addr = listener.local_addr().expect("local addr");
                let (server_config, cert_der) = self_signed_server_pair();

                // Server: accept one connection, complete the handshake, send a payload,
                // then close cleanly so the client reader observes EOF.
                let payload = b"hello\0over-tls-\xc3\xa9";
                let server = thread::spawn(move || {
                    let (tcp, _) = listener.accept().expect("server accept");
                    let conn =
                        rustls::ServerConnection::new(server_config).expect("server connection");
                    let mut tls = rustls::StreamOwned::new(conn, tcp);
                    // Drive the handshake + write the payload.
                    tls.write_all(payload).expect("server write");
                    tls.flush().expect("server flush");
                    // Give the client time to read before tearing the socket down.
                    thread::sleep(Duration::from_millis(150));
                    // Send a TLS close_notify, then drop to close the socket → client EOF.
                    tls.conn.send_close_notify();
                    let _ = tls.flush();
                    drop(tls);
                });

                let client = client_stream_trusting(addr, cert_der);
                let stream_ptr = HewTlsStream::from_stream(client);

                let (test_id, rx) = register_tls_actor_events();
                let state = TlsTestActorState { test_id };
                // SAFETY: `state` is a valid POD snapshot for the spawn copy.
                let actor = unsafe {
                    actor::hew_actor_spawn(
                        (&raw const state).cast_mut().cast(),
                        std::mem::size_of::<TlsTestActorState>(),
                        Some(tls_test_dispatch),
                    )
                };
                assert!(!actor.is_null(), "test actor should spawn");
                assert_attach_setup_failure_is_fail_closed(stream_ptr, actor);

                // SAFETY: `stream_ptr` and `actor` are live for the attach.
                let attach_status = unsafe { attach_tls_for_test(stream_ptr, actor.cast()) };
                assert_eq!(attach_status, 0, "first attach should succeed");

                // SAFETY: both handles are live, but the stream already owns a reader.
                let second_status = unsafe { attach_tls_for_test(stream_ptr, actor.cast()) };
                assert_eq!(second_status, -1);
                assert_eq!(last_error_string(), "tls.attach: reader already attached");

                // The decrypted payload must arrive via on_data (possibly across chunks).
                let mut received = Vec::new();
                let deadline = Instant::now() + Duration::from_secs(5);
                while received.len() < payload.len() && Instant::now() < deadline {
                    match recv_tls_event(&rx, Duration::from_secs(5)) {
                        TlsActorEvent::Data(bytes) => received.extend_from_slice(&bytes),
                        TlsActorEvent::Closed => break,
                    }
                }
                assert_eq!(
                    received, payload,
                    "decrypted bytes must arrive via on_data exactly"
                );

                // Server close → reader observes EOF → on_close fires.
                let mut saw_close = false;
                let close_deadline = Instant::now() + Duration::from_secs(5);
                while Instant::now() < close_deadline {
                    match recv_tls_event(&rx, Duration::from_secs(5)) {
                        TlsActorEvent::Closed => {
                            saw_close = true;
                            break;
                        }
                        TlsActorEvent::Data(_) => {}
                    }
                }
                assert!(saw_close, "on_close must fire on server EOF");

                // The reap proof: hew_tls_close joins the reader (no hang); a close
                // that never joined is reported by the test runner's timeout.
                // SAFETY: `stream_ptr` was produced by `from_stream` and not yet freed.
                unsafe { hew_tls_close(stream_ptr) };

                server.join().expect("server thread");
                // SAFETY: `actor` is the live actor we spawned; stop quiesces it.
                unsafe { actor::hew_actor_stop(actor) };
                // SAFETY: `actor` is stopped above; free reclaims it exactly once.
                assert_eq!(unsafe { actor::hew_actor_free(actor) }, 0);
                unregister_tls_actor_events(test_id);
            },
        );
    }

    // ── Result retention: who owns the buffer hew_tls_read_result returns ────
    //
    // hew-lang/hew#2828. The compiler may only mint a caller-side release for
    // an extern result once the callee is known to keep no pointer into it, and
    // "the audit says fresh" is a proxy for that, not the answer. This measures
    // it at the real allocation site over a real handshake, and the answer is
    // recorded as `result-retention = "transferred"` on the symbol's
    // [[ownership.contracts]] row in scripts/runtime-export-classification.toml.
    //
    // Three probes, all on results obtained from a live stream:
    //
    //   R1  two results held live at once occupy DISTINCT allocations. A callee
    //       handing back a pointer into storage it keeps cannot satisfy this.
    //   R2  each result is SOLELY owned. `hew_bytes_push` forks a shared buffer
    //       (refcount > 1) and writes in place otherwise, so "the data pointer
    //       did not move" reads the runtime's own live-owner count at the real
    //       allocation. The payload is shorter than MIN_CAPACITY, so a push can
    //       never grow the buffer and the address can only move by forking.
    //   R3  releasing both results leaves the stream fully usable, so nothing
    //       the callee kept pointed into what the caller freed.
    //
    // R2's counterfactual is asserted inline: an explicitly retained second
    // reference DOES move the pointer, which is what makes the probe evidence
    // rather than a restatement of allocator behaviour.

    /// Read from `stream_ptr` until a non-empty chunk arrives or the deadline
    /// passes. A TLS record may not have been decrypted yet on the first call.
    fn read_result_until_data(stream_ptr: *mut HewTlsStream, size: c_int) -> HewTlsReadResult {
        let deadline = Instant::now() + Duration::from_secs(5);
        loop {
            // SAFETY: `stream_ptr` is a live stream owned by the caller.
            let result = unsafe { hew_tls_read_result(stream_ptr, size) };
            if result.data.len > 0 {
                return result;
            }
            assert!(
                Instant::now() < deadline,
                "expected decrypted bytes from the loopback server within 5s"
            );
            thread::sleep(Duration::from_millis(10));
        }
    }

    /// True when `triple` is the SOLE owner of its allocation: a push that
    /// cannot grow the buffer moves the data pointer only by forking a shared
    /// one. Mutates the copy it is given, never the caller's triple.
    ///
    /// The probe is OWNER-COUNT NEUTRAL, and has to be, because callers keep
    /// using the buffer afterwards. That is not free: on the shared reading
    /// `hew_bytes_push` reaches `ensure_unique`, which forks a private copy and
    /// *releases one reference to the original on the pusher's behalf* — the
    /// pusher's triple now points at the fork, so it has no use for the old
    /// reference. The probe kept the caller's triple pointing at the original,
    /// so it must put that reference back; otherwise the caller's later release
    /// is one too many and drops the buffer to zero early, and every subsequent
    /// release is a write into freed memory. See hew-lang/hew#2833.
    fn bytes_owner_is_sole(triple: BytesTriple) -> bool {
        assert!(
            !triple.ptr.is_null() && triple.offset == 0 && triple.len < 16,
            "the probe needs a non-empty unsliced buffer below MIN_CAPACITY so \
             a push cannot grow it: offset={} len={}",
            triple.offset,
            triple.len
        );
        let mut probe = triple;
        // SAFETY: `probe` is a valid triple; push is refcount-aware.
        unsafe { hew_bytes_push(&mut probe, b'!') };
        let unmoved = probe.ptr == triple.ptr;
        if !unmoved {
            // Shared: restore the reference `ensure_unique` consumed from the
            // caller's buffer, then release the fork it handed back. Both
            // allocations end this call with the owner count they arrived with.
            // SAFETY: `triple.ptr` is still live — the caller holds a
            // reference to it — and the forked buffer is ours to release once.
            unsafe {
                hew_bytes_clone_ref(triple.ptr);
                hew_bytes_drop(probe.ptr);
            }
        }
        unmoved
    }

    #[test]
    fn read_result_transfers_the_decrypted_buffer() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let addr = listener.local_addr().expect("local addr");
        let (server_config, cert_der) = self_signed_server_pair();

        // Two records, each shorter than MIN_CAPACITY so the R2 push cannot
        // grow the buffer, separated so the client sees them as two reads.
        let first = b"alpha";
        let second = b"bravo";
        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            let conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            tls.write_all(first).expect("server write 1");
            tls.flush().expect("server flush 1");
            thread::sleep(Duration::from_millis(100));
            tls.write_all(second).expect("server write 2");
            tls.flush().expect("server flush 2");
            thread::sleep(Duration::from_millis(300));
            tls.conn.send_close_notify();
            let _ = tls.flush();
            drop(tls);
        });

        let client = client_stream_trusting(addr, cert_der);
        let stream_ptr = HewTlsStream::from_stream(client);

        let a = read_result_until_data(stream_ptr, 8);
        let b = read_result_until_data(stream_ptr, 8);
        assert_eq!(a.status, TLS_STATUS_SUCCESS);
        assert_eq!(b.status, TLS_STATUS_SUCCESS);

        // R1 — two live results, two allocations.
        assert_ne!(
            a.data.ptr, b.data.ptr,
            "two results held live at once must occupy distinct allocations; a \
             shared address would mean the stream handed back storage it keeps"
        );

        // R2 — each is solely owned, so exactly one release balances each.
        assert!(
            bytes_owner_is_sole(a.data),
            "the first result must be solely owned by the caller"
        );
        assert!(
            bytes_owner_is_sole(b.data),
            "the second result must be solely owned by the caller"
        );

        // R2's counterfactual: with a second reference outstanding the same
        // probe reports NOT sole, so it is reading the owner count rather than
        // reporting a constant. `bytes_owner_is_sole` is owner-count neutral,
        // so this reference is still outstanding when the probe returns.
        // SAFETY: `a.data.ptr` is a live bytes allocation.
        unsafe { hew_bytes_clone_ref(a.data.ptr) };
        assert!(
            !bytes_owner_is_sole(a.data),
            "the sole-ownership probe must be able to say no, or it proves nothing"
        );
        // SAFETY: releases the reference taken immediately above, leaving the
        // caller's own reference from `hew_tls_read_result` for R3.
        unsafe { hew_bytes_drop(a.data.ptr) };

        // R3 — release both results; the stream keeps working, so it kept no
        // pointer into what the caller just freed.
        // SAFETY: each result is released exactly once, by the release the
        // audited contract names.
        unsafe {
            hew_bytes_drop(a.data.ptr);
            hew_bytes_drop(b.data.ptr);
        }
        // SAFETY: `stream_ptr` is still live; this is a normal read.
        let after = unsafe { hew_tls_read_result(stream_ptr, 8) };
        assert_eq!(
            after.status, TLS_STATUS_SUCCESS,
            "the stream must remain usable after the caller released every \
             buffer it was handed"
        );
        if !after.data.ptr.is_null() {
            // SAFETY: a third result is ours to release on the same terms.
            unsafe { hew_bytes_drop(after.data.ptr) };
        }

        // SAFETY: `stream_ptr` came from `from_stream` and is freed once.
        unsafe { hew_tls_close(stream_ptr) };
        server.join().expect("server thread");
    }

    #[test]
    fn close_reaps_an_attached_reader_without_hanging() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "tls::tests::close_reaps_an_attached_reader_without_hanging",
            &[],
            || {
                // The server sends no data and leaves the
                // connection open. Close must cancel and join the attached reader,
                // whether it has entered its blocking read yet or not.
                let _runtime = NetErrorSlotRuntimeGuard::new();

                let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
                let addr = listener.local_addr().expect("local addr");
                let (server_config, cert_der) = self_signed_server_pair();

                // Server: complete the handshake, then hold the connection open and
                // silent until the client tears it down. Keep the StreamOwned alive in
                // the `keep_open` channel so the socket is not closed early.
                let (done_tx, done_rx) = mpsc::channel::<()>();
                let server = thread::spawn(move || {
                    let (tcp, _) = listener.accept().expect("server accept");
                    let mut conn =
                        rustls::ServerConnection::new(server_config).expect("server connection");
                    // Drive the handshake to completion without sending app data.
                    let _ = conn.complete_io(&mut { tcp.try_clone().expect("clone tcp") });
                    let _tls = rustls::StreamOwned::new(conn, tcp);
                    // Hold the connection open until the client closes.
                    let _ = done_rx.recv_timeout(Duration::from_secs(10));
                });

                let client = client_stream_trusting(addr, cert_der);
                let stream_ptr = HewTlsStream::from_stream(client);

                let (test_id, _rx) = register_tls_actor_events();
                let state = TlsTestActorState { test_id };
                // SAFETY: `state` is a valid POD snapshot for the spawn copy.
                let actor = unsafe {
                    actor::hew_actor_spawn(
                        (&raw const state).cast_mut().cast(),
                        std::mem::size_of::<TlsTestActorState>(),
                        Some(tls_test_dispatch),
                    )
                };
                assert!(!actor.is_null(), "test actor should spawn");
                // SAFETY: `stream_ptr` and `actor` are live for the attach.
                let attach_status = unsafe { attach_tls_for_test(stream_ptr, actor.cast()) };
                assert_eq!(attach_status, 0, "attach should succeed");

                // Clone the inner Arc BEFORE close so we can inspect `reader_exited`
                // after `hew_tls_close` frees the outer HewTlsStream.
                // SAFETY: `stream_ptr` is live at this point; we read (not move) the Arc.
                let inner_arc = Arc::clone(unsafe { &(*stream_ptr).inner });

                // The reap proof: closing an attached reader returns, and the
                // join-proof below shows it joined rather than detached. A close that
                // never returns is reported by the test runner's timeout.
                // SAFETY: `stream_ptr` was produced by `from_stream` and not yet freed.
                unsafe { hew_tls_close(stream_ptr) };

                // JOIN-PROOF: `reader_exited` is set (Release) by the reader immediately
                // before it returns. `hew_tls_close` calls `join.join()` before returning,
                // so the join synchronizes this write — meaning the flag MUST be true the
                // instant `hew_tls_close` returns. If `join.join()` is replaced with
                // `drop(join)` (detaching the reader), `hew_tls_close` can return before
                // the reader sets the flag and this assertion fails.
                assert!(
                    inner_arc.reader_exited.load(Ordering::Acquire),
                    "reader_exited must be set immediately after hew_tls_close — \
             this can only be true if hew_tls_close called join.join(), \
             not drop(join); a detached reader would not yet have set this flag"
                );

                let _ = done_tx.send(());
                server.join().expect("server thread");
                // SAFETY: `actor` is the live actor we spawned; stop quiesces it.
                unsafe { actor::hew_actor_stop(actor) };
                // SAFETY: `actor` is stopped above; free reclaims it exactly once.
                assert_eq!(unsafe { actor::hew_actor_free(actor) }, 0);
                unregister_tls_actor_events(test_id);
            },
        );
    }

    /// FFI enum/status-code parity guard.
    ///
    /// `tls.hew` declares its own `TLS_STATUS_*` constants (there is no
    /// shared Rust/Hew constant for this ABI-level status code) that must
    /// stay numerically identical to this file's `TLS_STATUS_*` consts, or
    /// the Hew-side `tls_error_from_status` dispatch silently misroutes.
    /// This test parses the `.hew` declarations via `include_str!` and pins
    /// each literal against the Rust-side value.
    #[test]
    fn hew_binding_pins_tls_status_constants() {
        let hew_src = include_str!("../../std/net/tls/tls.hew");

        let pins: &[(&str, c_int)] = &[
            ("TLS_STATUS_SUCCESS", TLS_STATUS_SUCCESS),
            ("TLS_STATUS_RETRYABLE", TLS_STATUS_RETRYABLE),
            ("TLS_STATUS_TLS_ERROR", TLS_STATUS_TLS_ERROR),
            ("TLS_STATUS_IO_ERROR", TLS_STATUS_IO_ERROR),
            ("TLS_CONNECT_INVALID_ARGUMENT", TLS_CONNECT_INVALID_ARGUMENT),
            ("TLS_CONNECT_TIMED_OUT", TLS_CONNECT_TIMED_OUT),
            ("TLS_CONNECT_OS", TLS_CONNECT_OS),
        ];

        for (name, expected) in pins {
            let decl = hew_src
                .lines()
                .map(str::trim)
                .find(|line| line.starts_with(&format!("const {name}:")))
                .unwrap_or_else(|| panic!("tls.hew must declare `const {name}`"));
            let literal = decl
                .rsplit('=')
                .next()
                .unwrap_or(decl)
                .trim()
                .trim_end_matches(';')
                .trim();
            let parsed: c_int = literal
                .parse()
                .unwrap_or_else(|e| panic!("tls.hew `{name}` value {literal:?} not an int: {e}"));
            assert_eq!(
                parsed, *expected,
                "tls.hew `{name}` = {parsed} must match Rust `{name}` = {expected}"
            );
        }
    }

    #[test]
    fn tls_error_visible_across_worker_threads() {
        use crate::net_error_slot_test_support::{
            across_workers, run_in_isolated_test_process, NetErrorSlotRuntimeGuard,
        };
        run_in_isolated_test_process(
            "tls::tests::tls_error_visible_across_worker_threads",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();
                for _ in 0..3 {
                    across_workers(
                        || {
                            // SAFETY: null denotes an empty hostname and no PEM input.
                            assert!(unsafe {
                                hew_tls_connect(std::ptr::null(), 443, 0, std::ptr::null(), 0, 0)
                            }
                            .is_null());
                        },
                        || {
                            assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_INVALID_ARGUMENT);
                            assert_eq!(hew_tls_connect_errno(), 0);
                            assert_eq!(last_error_string(), "tls.connect: host is empty");
                        },
                    );
                    across_workers(
                        || {
                            record_connect_failure(&ConnectFailure {
                                class: TLS_CONNECT_OS,
                                kind: hew_runtime::stream_error::IO_ERROR_KIND_CONNECTION_REFUSED,
                                errno: 111,
                                message: "refused".into(),
                            });
                        },
                        || {
                            assert_eq!(hew_tls_connect_failure(), TLS_CONNECT_OS);
                            assert_eq!(hew_tls_connect_errno(), 111);
                            assert_eq!(
                                hew_tls_last_error_kind(),
                                hew_runtime::stream_error::IO_ERROR_KIND_CONNECTION_REFUSED
                            );
                            assert_eq!(hew_tls_last_errno(), 111);
                            assert_eq!(last_error_string(), "tls.connect: refused");
                        },
                    );
                }
            },
        );
    }

    #[test]
    fn read_and_write_io_errors_preserve_errno_and_error_kind() {
        use hew_runtime::stream_error::{
            IO_ERROR_KIND_CONNECTION_CLOSED, IO_ERROR_KIND_CONNECTION_REFUSED,
            IO_ERROR_KIND_TIMED_OUT, IO_ERROR_KIND_UNCLASSIFIED,
        };

        clear_tls_last_error();
        let mut reset_reader = MockReader::error(ErrorKind::ConnectionReset, "peer reset");
        let reset = read_tls_vec(&mut reset_reader, 32);
        assert_eq!(reset.status, TLS_STATUS_IO_ERROR);
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_CONNECTION_CLOSED);
        assert_eq!(last_error_string(), "hew_tls_read: io error: peer reset");

        let pipe_err = io::Error::new(ErrorKind::BrokenPipe, "broken pipe");
        let (pipe_status, pipe_msg) = classify_tls_error("hew_tls_write", &pipe_err);
        set_tls_last_error_from_io(&pipe_err, pipe_msg);
        assert_eq!(pipe_status, TLS_STATUS_IO_ERROR);
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_CONNECTION_CLOSED);

        #[cfg(windows)]
        let refused_errno: i32 = 10_061;
        #[cfg(not(windows))]
        let refused_errno: i32 = libc::ECONNREFUSED;
        let raw_refused = io::Error::from_raw_os_error(refused_errno);
        let (_, msg) = classify_tls_error("hew_tls_read", &raw_refused);
        set_tls_last_error_from_io(&raw_refused, msg);
        assert_eq!(hew_tls_last_errno(), i64::from(refused_errno));
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_CONNECTION_REFUSED);

        let mut timed_out_reader = MockReader::error(ErrorKind::TimedOut, "slow");
        let timed = read_tls_vec(&mut timed_out_reader, 32);
        assert_eq!(timed.status, TLS_STATUS_RETRYABLE);
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_TIMED_OUT);

        let mut alert_reader = MockReader::error(ErrorKind::InvalidData, "bad alert");
        let alert = read_tls_vec(&mut alert_reader, 32);
        assert_eq!(alert.status, TLS_STATUS_TLS_ERROR);
        assert_eq!(hew_tls_last_errno(), 0);
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);

        // Success clears errno and error kind alongside the error message.
        let mut ok_reader = MockReader::bytes(b"ok");
        let ok = read_tls_vec(&mut ok_reader, 32);
        assert_eq!(ok.status, TLS_STATUS_SUCCESS);
        assert_eq!(hew_tls_last_errno(), 0);
        assert_eq!(hew_tls_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        assert!(last_error_string().is_empty());
        free_vec(&ok.data);
    }

    #[test]
    fn bundled_config_and_provider_are_cached_without_leaking_pem_trust() {
        let provider_a = tls_provider();
        let provider_b = tls_provider();
        assert!(
            Arc::ptr_eq(&provider_a, &provider_b),
            "aws-lc crypto provider must be cached in OnceLock"
        );

        let bundled_a = client_config(Trust::Bundled, KeyExchange::Any).expect("bundled config 1");
        let bundled_b = client_config(Trust::Bundled, KeyExchange::Any).expect("bundled config 2");
        assert!(
            Arc::ptr_eq(&bundled_a, &bundled_b),
            "Trust::Bundled ClientConfig must be reused across connections"
        );

        let (ca_pem, _) = ca_and_server();
        let pem_cfg =
            client_config(Trust::Pem(ca_pem.as_bytes()), KeyExchange::Any).expect("PEM config");
        assert!(
            !Arc::ptr_eq(&bundled_a, &pem_cfg),
            "custom PEM trust must never alias the shared bundled config"
        );

        let bundled_c = client_config(Trust::Bundled, KeyExchange::Any).expect("bundled config 3");
        assert!(Arc::ptr_eq(&bundled_a, &bundled_c));
    }

    fn wait_for_active_reader_parked(shared_inner: &TlsShared, round: usize) {
        let park_deadline = Instant::now() + Duration::from_secs(2);
        while shared_inner.read_io.try_lock().is_ok() {
            assert!(
                Instant::now() < park_deadline,
                "round {round}: active reader never re-entered read_io"
            );
            thread::sleep(Duration::from_millis(1));
        }
    }

    #[test]
    fn write_completes_without_waiting_for_blocked_active_reader() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "tls::tests::write_completes_without_waiting_for_blocked_active_reader",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();

                let (ca_pem, server_config) = ca_and_server();
                let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
                let port = c_int::from(listener.local_addr().expect("local addr").port());

                let (server_seen_tx, server_seen_rx) = mpsc::channel::<Instant>();
                let rounds = 3usize;
                let payload = b"concurrent-write";
                let ack = b"ack";

                let server = thread::spawn(move || {
                    let (tcp, _) = listener.accept().expect("server accept");
                    tcp.set_read_timeout(Some(Duration::from_secs(5)))
                        .expect("server read timeout");
                    tcp.set_write_timeout(Some(Duration::from_secs(5)))
                        .expect("server write timeout");
                    let conn =
                        rustls::ServerConnection::new(server_config).expect("server connection");
                    let mut tls = rustls::StreamOwned::new(conn, tcp);

                    // Signal that the handshake is complete and the active reader is live.
                    tls.write_all(b"ready").expect("server greeting");
                    tls.flush().expect("flush greeting");

                    for _ in 0..rounds {
                        let mut received = vec![0u8; payload.len()];
                        tls.read_exact(&mut received)
                            .expect("server receive concurrent write");
                        assert_eq!(received, payload);
                        server_seen_tx
                            .send(Instant::now())
                            .expect("send server receive timestamp");
                        tls.write_all(ack).expect("server ack");
                        tls.flush().expect("flush ack");
                    }
                });

                let stream =
                    connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
                assert!(!stream.is_null(), "connect failed: {}", last_error_string());

                let (test_id, rx) = register_tls_actor_events();
                let state = TlsTestActorState { test_id };
                // SAFETY: `state` is a valid POD snapshot for the spawn copy.
                let actor = unsafe {
                    actor::hew_actor_spawn(
                        (&raw const state).cast_mut().cast(),
                        std::mem::size_of::<TlsTestActorState>(),
                        Some(tls_test_dispatch),
                    )
                };
                assert!(!actor.is_null(), "test actor should spawn");
                // SAFETY: `stream` and `actor` are live for the attach.
                assert_eq!(unsafe { attach_tls_for_test(stream, actor.cast()) }, 0);
                assert_eq!(
                    recv_tls_event(&rx, Duration::from_secs(3)),
                    TlsActorEvent::Data(b"ready".to_vec())
                );

                // SAFETY: `stream` is live; borrow its shared state to observe `read_io`.
                let shared_inner = Arc::clone(unsafe { &(*stream).inner });

                for round in 0..rounds {
                    wait_for_active_reader_parked(&shared_inner, round);

                    let started = Instant::now();
                    let mut status = -1;
                    // SAFETY: `stream` is live and `payload` is valid.
                    let written = unsafe {
                        hew_tls_write(stream, payload.as_ptr(), payload.len(), &raw mut status)
                    };
                    let write_elapsed = started.elapsed();
                    assert_eq!(
                        (written, status),
                        (
                            c_int::try_from(payload.len()).expect("payload fits c_int"),
                            TLS_STATUS_SUCCESS
                        )
                    );
                    assert!(
                        write_elapsed < Duration::from_millis(100),
                        "round {round}: concurrent write stalled behind active reader for \
                         {write_elapsed:?} (TLS_READER_TIMEOUT is {TLS_READER_TIMEOUT:?})"
                    );

                    let seen_at = server_seen_rx
                        .recv_timeout(Duration::from_secs(3))
                        .expect("server received payload");
                    let delivery_elapsed = seen_at.saturating_duration_since(started);
                    assert!(
                        delivery_elapsed < Duration::from_millis(100),
                        "round {round}: server received payload after {delivery_elapsed:?}"
                    );

                    assert_eq!(
                        recv_tls_event(&rx, Duration::from_secs(3)),
                        TlsActorEvent::Data(ack.to_vec())
                    );
                }

                // SAFETY: releases the single stream owner and joins the reader.
                unsafe { hew_tls_close(stream) };
                assert!(shared_inner.reader_exited.load(Ordering::Acquire));

                server.join().expect("server thread");
                // SAFETY: stop and free the spawned test actor once.
                unsafe { actor::hew_actor_stop(actor) };
                // SAFETY: actor stopped above.
                assert_eq!(unsafe { actor::hew_actor_free(actor) }, 0);
                unregister_tls_actor_events(test_id);
            },
        );
    }

    #[test]
    fn large_write_and_buffered_small_reads_preserve_every_byte() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        // Exceed rustls's 64 KiB internal send buffer to verify multi-chunk
        // writes drain cleanly without hitting WriteZero.
        let payload: Vec<u8> = (0..(128 * 1024))
            .map(|i| u8::try_from(i % 251).expect("mod 251 fits u8"))
            .collect();
        let expected_len = payload.len();
        let reply_payload = b"buffered-fast-path-check";

        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            tcp.set_read_timeout(Some(Duration::from_secs(5)))
                .expect("server read timeout");
            let conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            let mut received = vec![0u8; expected_len];
            tls.read_exact(&mut received).expect("server read large");
            tls.write_all(reply_payload).expect("server reply");
            tls.flush().expect("server flush");
            tls.conn.send_close_notify();
            let _ = tls.flush();
            received
        });

        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        let mut status = -1;
        // SAFETY: `stream` is live and `payload` is valid.
        let written =
            unsafe { hew_tls_write(stream, payload.as_ptr(), payload.len(), &raw mut status) };
        assert_eq!(
            (written, status),
            (
                c_int::try_from(payload.len()).expect("payload fits c_int"),
                TLS_STATUS_SUCCESS
            )
        );

        // Read the server reply in tiny 4-byte slices to exercise the buffered
        // plaintext fast path across multiple reads.
        let mut reply = Vec::new();
        while reply.len() < reply_payload.len() {
            // SAFETY: `stream` is live.
            let chunk = unsafe { hew_tls_read(stream, 4, &raw mut status) };
            assert_eq!(status, TLS_STATUS_SUCCESS);
            assert!(chunk.len > 0, "unexpected EOF before full reply");
            reply.extend_from_slice(&vec_bytes(&chunk));
            free_vec(&chunk);
        }
        assert_eq!(reply, reply_payload);

        // Clean close_notify EOF follows the buffered reply.
        // SAFETY: `stream` is live.
        let eof = unsafe { hew_tls_read(stream, 16, &raw mut status) };
        assert_eq!(status, TLS_STATUS_SUCCESS);
        assert_eq!(eof.len, 0);

        // SAFETY: releases the single stream owner.
        unsafe { hew_tls_close(stream) };
        let server_received = server.join().expect("server thread");
        assert_eq!(server_received, payload);
    }

    #[test]
    fn read_tls_vec_clamps_oversized_requests_to_read_buffer_size() {
        let oversized = vec![0x5au8; READ_BUFFER_SIZE + 1024];
        let mut reader = MockReader::bytes(&oversized);
        let result = read_tls_vec(&mut reader, 65_536);
        assert_eq!(result.status, TLS_STATUS_SUCCESS);
        assert_eq!(result.data.len as usize, READ_BUFFER_SIZE);
        assert_eq!(vec_bytes(&result.data), &oversized[..READ_BUFFER_SIZE]);
        free_vec(&result.data);
    }

    #[test]
    fn cancelled_write_before_lock_transmits_zero_bytes_after_close() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "tls::tests::cancelled_write_before_lock_transmits_zero_bytes_after_close",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();
                let (ca_pem, server_config) = ca_and_server();
                let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
                let port = c_int::from(listener.local_addr().expect("local addr").port());

                let server = thread::spawn(move || {
                    let (tcp, _) = listener.accept().expect("server accept");
                    tcp.set_read_timeout(Some(Duration::from_secs(5)))
                        .expect("server read timeout");
                    let conn =
                        rustls::ServerConnection::new(server_config).expect("server connection");
                    let mut tls = rustls::StreamOwned::new(conn, tcp);
                    let mut received = Vec::new();
                    tls.read_to_end(&mut received)
                        .expect("server clean EOF after close_notify");
                    received
                });

                let stream =
                    connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
                assert!(!stream.is_null(), "connect failed: {}", last_error_string());

                // SAFETY: `stream` is live until closed below.
                let inner = Arc::clone(unsafe { &(*stream).inner });
                let secret = b"abandoned-secret";
                let triple = BytesTriple {
                    ptr: secret.as_ptr().cast_mut(),
                    offset: 0,
                    len: u32::try_from(secret.len()).expect("secret fits u32"),
                };

                // Hold `write_io` while an async write queues on it, cancel that write
                // before releasing `write_io`, and confirm zero plaintext is encrypted.
                let write_guard = inner.write_io.lock().expect("lock write_io");
                let pending = crate::test_operation::Pending::start(|waker| {
                    // SAFETY: `stream` and `triple` stay live through submission.
                    unsafe { native_io::hew_async_tls_write(stream, &raw const triple, waker) }
                });
                thread::sleep(Duration::from_millis(30));
                pending.cancel();
                drop(write_guard);
                pending.drain();

                assert!(
                    !inner.has_pending_write.load(Ordering::Acquire),
                    "cancelled write must not queue ciphertext"
                );

                // SAFETY: releases the single stream owner and sends close_notify.
                unsafe { hew_tls_close(stream) };
                let server_received = server.join().expect("server thread");
                assert!(
                    server_received.is_empty(),
                    "cancelled write leaked {} bytes after close",
                    server_received.len()
                );
            },
        );
    }

    #[test]
    fn retry_after_partial_write_delivers_exact_bytes_without_duplication() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        let total_len = 4 * 1024 * 1024;
        let payload: Vec<u8> = (0..total_len)
            .map(|i| u8::try_from((i * 31 + 7) % 251).expect("mod 251 fits u8"))
            .collect();
        let (release_server_tx, release_server_rx) = mpsc::channel::<()>();

        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            tcp.set_read_timeout(Some(Duration::from_secs(10)))
                .expect("server read timeout");
            let mut conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tcp_hs = tcp.try_clone().expect("clone server tcp");
            while conn.is_handshaking() {
                conn.complete_io(&mut tcp_hs)
                    .expect("complete server handshake");
            }
            // Read nothing until the client has met a full connection, or is gone.
            let _ = release_server_rx.recv();
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            let mut received = Vec::with_capacity(total_len);
            tls.read_to_end(&mut received)
                .expect("server read all bytes");
            received
        });

        let stream = connect_with_io(
            "localhost",
            port,
            TLS_TRUST_PEM,
            ca_pem.as_bytes(),
            3_000,
            15,
        );
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        // How much a connection holds is up to the kernel, so send the payload
        // again until a write meets a full one.
        let mut offset = 0usize;
        let mut rounds = 1;
        let mut released_server = false;
        let deadline = Instant::now() + Duration::from_secs(15);
        while offset < payload.len() || !released_server {
            if offset == payload.len() {
                offset = 0;
                rounds += 1;
            }
            assert!(
                Instant::now() < deadline,
                "timed out writing payload at offset {offset}/{}",
                payload.len()
            );
            let mut status = -1;
            let remaining = &payload[offset..];
            // SAFETY: `stream` is live and `remaining` is valid.
            let written = unsafe {
                hew_tls_write(stream, remaining.as_ptr(), remaining.len(), &raw mut status)
            };
            match status {
                TLS_STATUS_SUCCESS => {
                    let count = usize::try_from(written).expect("non-negative write count");
                    if count < remaining.len() && !released_server {
                        release_server_tx.send(()).expect("server waits");
                        released_server = true;
                    }
                    offset += count;
                }
                TLS_STATUS_RETRYABLE => {
                    assert_eq!(written, -1);
                    if !released_server {
                        release_server_tx.send(()).expect("server waits");
                        released_server = true;
                    }
                    thread::sleep(Duration::from_millis(2));
                }
                other => panic!(
                    "unexpected write status {other} at offset {offset}: {}",
                    last_error_string()
                ),
            }
        }

        // SAFETY: releases the single owner and flushes remaining ciphertext + close_notify.
        unsafe { hew_tls_close(stream) };
        let received = server.join().expect("server thread");
        assert_eq!(
            received.len(),
            payload.len() * rounds,
            "no duplicated or lost bytes"
        );
        assert!(received
            .chunks(payload.len())
            .all(|round| round == payload.as_slice()));
    }

    #[test]
    fn read_flushes_stranded_pending_write_ciphertext_before_blocking() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        let request = vec![0x42u8; 64 * 1024];
        let expected_len = request.len();
        let reply = b"reply-after-pending-flush";

        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            tcp.set_read_timeout(Some(Duration::from_secs(5)))
                .expect("server read timeout");
            let conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            let mut received = vec![0u8; expected_len];
            tls.read_exact(&mut received)
                .expect("server receive full 64 KiB request");
            tls.write_all(reply).expect("server send reply");
            tls.flush().expect("server flush reply");
            tls.conn.send_close_notify();
            let _ = tls.flush();
            received
        });

        let stream = connect_with_io(
            "localhost",
            port,
            TLS_TRUST_PEM,
            ca_pem.as_bytes(),
            3_000,
            2_000,
        );
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        // Simulate ciphertext already drained from `conn` into `WriteHalf.pending`
        // (left stranded after a partial write when `conn.wants_write()` is false).
        {
            // SAFETY: `stream` is live.
            let inner = unsafe { &(*stream).inner };
            let mut write_guard = inner.write_io.lock().expect("lock write_io");
            let write_half = write_guard.as_mut().expect("write half open");
            let mut conn_guard = inner.conn.lock().expect("lock conn");
            let conn = conn_guard.as_mut().expect("conn open");
            let mut sent = 0usize;
            while sent < request.len() {
                let n = conn.writer().write(&request[sent..]).expect("encrypt");
                sent += n;
                drain_conn_writes(conn, &mut write_half.pending).expect("drain ciphertext");
            }
            assert!(!conn.wants_write());
            write_half.sync_pending_flag(inner);
            assert!(inner.has_pending_write.load(Ordering::Acquire));
        }

        // Next operation is a read, not another write: it must flush the
        // stranded pending ciphertext before blocking for the server's reply.
        let mut status = -1;
        // SAFETY: `stream` is live.
        let received_reply = unsafe { hew_tls_read(stream, 64, &raw mut status) };
        assert_eq!(status, TLS_STATUS_SUCCESS, "{}", last_error_string());
        assert_eq!(vec_bytes(&received_reply), reply);
        free_vec(&received_reply);

        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };
        let server_received = server.join().expect("server thread");
        assert_eq!(server_received, request);
    }

    #[test]
    fn close_after_large_write_with_tls13_tickets_delivers_all_bytes_without_rst() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        let payload: Vec<u8> = (0..(1024 * 1024))
            .map(|i| u8::try_from((i * 17 + 3) % 251).expect("mod 251 fits u8"))
            .collect();
        let expected_len = payload.len();

        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            tcp.set_read_timeout(Some(Duration::from_secs(10)))
                .expect("server read timeout");
            let mut conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tcp_hs = tcp.try_clone().expect("clone server tcp");
            // Complete TLS 1.3 handshake (which automatically emits NewSessionTicket
            // messages to the client that a write-only client never reads).
            while conn.is_handshaking() || conn.wants_write() {
                conn.complete_io(&mut tcp_hs)
                    .expect("complete server handshake + session tickets");
            }
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            let mut received = Vec::with_capacity(expected_len);
            tls.read_to_end(&mut received)
                .expect("server must receive all 1 MiB + clean EOF without TCP RST");
            received
        });

        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        // Write 1 MiB without ever reading the server's NewSessionTicket records,
        // then immediately close.
        let mut offset = 0usize;
        while offset < payload.len() {
            let mut status = -1;
            let remaining = &payload[offset..];
            // SAFETY: `stream` is live and `remaining` is valid.
            let written = unsafe {
                hew_tls_write(stream, remaining.as_ptr(), remaining.len(), &raw mut status)
            };
            assert_eq!(status, TLS_STATUS_SUCCESS, "{}", last_error_string());
            offset += usize::try_from(written).expect("non-negative write count");
        }
        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };

        let received = server.join().expect("server thread");
        assert_eq!(received.len(), payload.len());
        assert_eq!(received, payload);
    }

    #[test]
    fn fragmented_tls_record_respects_single_io_deadline() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());
        let (stop_tx, stop_rx) = mpsc::channel::<()>();

        let server = thread::spawn(move || {
            let (mut tcp, _) = listener.accept().expect("server accept");
            let mut conn = rustls::ServerConnection::new(server_config).expect("server connection");
            while conn.is_handshaking() {
                conn.complete_io(&mut tcp).expect("server handshake");
            }
            // Drip-feed an incomplete TLS application-data record header/body
            // faster than the 120 ms timeout; the client must still time out at
            // the single logical deadline instead of resetting the clock per byte.
            let partial_record = [0x17u8, 0x03, 0x03, 0x00, 0x40, 0xaa, 0xbb, 0xcc, 0xdd, 0xee];
            for byte in partial_record {
                if stop_rx.try_recv().is_ok() {
                    break;
                }
                if tcp.write_all(&[byte]).is_err() {
                    break;
                }
                thread::sleep(Duration::from_millis(35));
            }
            let _ = stop_rx.recv_timeout(Duration::from_secs(2));
        });

        let stream = connect_with_io(
            "localhost",
            port,
            TLS_TRUST_PEM,
            ca_pem.as_bytes(),
            3_000,
            120,
        );
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        let started = Instant::now();
        let mut status = -1;
        // SAFETY: `stream` is live.
        let result = unsafe { hew_tls_read(stream, 64, &raw mut status) };
        let elapsed = started.elapsed();

        assert_eq!(status, TLS_STATUS_RETRYABLE);
        assert_eq!(result.len, 0);
        assert!(
            elapsed >= Duration::from_millis(100) && elapsed < Duration::from_millis(350),
            "fragmented record must respect the single 120 ms deadline (elapsed {elapsed:?})"
        );

        let _ = stop_tx.send(());
        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };
        server.join().expect("server thread");
    }

    #[test]
    fn fatal_tls_alert_flush_does_not_block_behind_busy_writer() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        let server = thread::spawn(move || {
            let (mut tcp, _) = listener.accept().expect("server accept");
            let mut conn = rustls::ServerConnection::new(server_config).expect("server connection");
            while conn.is_handshaking() {
                conn.complete_io(&mut tcp).expect("server handshake");
            }
            // Send a malformed TLS application-data record to trigger a fatal
            // rustls decode/decrypt alert on the client.
            let _ = tcp.write_all(&[0x17, 0x03, 0x03, 0x00, 0x05, 0xff, 0xff, 0xff, 0xff, 0xff]);
            let _ = tcp.flush();
        });

        let stream = connect_with("localhost", port, TLS_TRUST_PEM, ca_pem.as_bytes(), 3_000);
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        // Hold `write_io` to simulate an in-flight/stalled writer while the
        // reader encounters a fatal TLS protocol error.
        // SAFETY: `stream` is live.
        let write_guard = unsafe { &(*stream).inner }
            .write_io
            .lock()
            .expect("lock write_io");
        let mut status = -1;
        // SAFETY: `stream` is live.
        let read_data = unsafe { hew_tls_read(stream, 64, &raw mut status) };
        drop(write_guard);

        assert_eq!(read_data.len, 0);
        assert_eq!(status, TLS_STATUS_TLS_ERROR);

        // Subsequent write on the fatally errored connection also surfaces TLS error.
        let mut write_status = -1;
        // SAFETY: `stream` is live and `b"after-alert"` is readable.
        let written = unsafe {
            hew_tls_write(
                stream,
                b"after-alert".as_ptr(),
                b"after-alert".len(),
                &raw mut write_status,
            )
        };
        assert_eq!(written, -1);
        assert_eq!(write_status, TLS_STATUS_TLS_ERROR);

        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };
        server.join().expect("server thread");
    }

    #[test]
    fn a_post_quantum_connection_needs_a_hybrid_server() {
        for (provider, accepted) in [(tls_provider(), true), (classical_provider(), false)] {
            let (ca_pem, server_config) = ca_and_server_with_provider(provider);
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = c_int::from(listener.local_addr().expect("address").port());
            let server = thread::spawn(move || {
                let (mut tcp, _) = listener.accept().expect("accept");
                let mut tls = rustls::ServerConnection::new(server_config).expect("server");
                while tls.is_handshaking() {
                    tls.complete_io(&mut tcp).ok()?;
                }
                tls.negotiated_key_exchange_group()
                    .map(rustls::crypto::SupportedKxGroup::name)
            });
            let connected = connect_validated(
                "localhost",
                port,
                TLS_TRUST_PEM | TLS_REQUIRE_POST_QUANTUM,
                ca_pem.as_bytes(),
                5_000,
                5_000,
                None,
            );
            assert_eq!(
                server.join().expect("server thread"),
                accepted.then_some(rustls::NamedGroup::X25519MLKEM768)
            );
            match connected {
                Ok(_) => assert!(accepted, "connected without ML-KEM"),
                Err(failure) => {
                    assert!(!accepted, "{failure:?}");
                    assert_eq!(failure.class, TLS_CONNECT_TLS);
                }
            }
        }
    }

    #[test]
    fn unknown_trust_bits_are_refused() {
        assert!(client_policy(4, b"").is_none());
        assert!(client_policy(-1, b"").is_none());
    }

    #[test]
    fn shared_client_config_enables_tls13_session_resumption() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let addr = listener.local_addr().expect("local addr");

        let server = thread::spawn(move || {
            for _ in 0..2 {
                let (tcp, _) = listener.accept().expect("server accept");
                let conn = rustls::ServerConnection::new(Arc::clone(&server_config))
                    .expect("server connection");
                let mut tls = rustls::StreamOwned::new(conn, tcp);
                tls.write_all(b"hi").expect("server greeting");
                tls.flush().expect("server flush");
                tls.conn.send_close_notify();
                let _ = tls.flush();
            }
        });

        // Build one shared ClientConfig via the same helper used for Trust::Bundled.
        let config = client_config(Trust::Pem(ca_pem.as_bytes()), KeyExchange::Any)
            .expect("shared client config");
        let mut kinds = Vec::new();
        for _ in 0..2 {
            let mut tcp = TcpStream::connect(addr).expect("tcp connect");
            let server_name = ServerName::try_from("localhost").expect("server name");
            let mut conn = rustls::ClientConnection::new(Arc::clone(&config), server_name)
                .expect("client connection");
            complete_handshake(
                &mut conn,
                &mut tcp,
                Some(Instant::now() + Duration::from_secs(3)),
            )
            .expect("handshake");
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            let mut buf = [0u8; 16];
            // Read greeting so TLS 1.3 NewSessionTicket is processed and stored
            // in the shared ClientConfig's session cache.
            let n = tls.read(&mut buf).expect("read greeting");
            assert_eq!(&buf[..n], b"hi");
            kinds.push(tls.conn.handshake_kind());
        }

        server.join().expect("server thread");
        assert_eq!(kinds[0], Some(rustls::HandshakeKind::Full));
        assert_eq!(kinds[1], Some(rustls::HandshakeKind::Resumed));
    }

    #[test]
    fn read_does_not_block_on_busy_writer_when_pending_write_is_set() {
        let (ca_pem, server_config) = ca_and_server();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback");
        let port = c_int::from(listener.local_addr().expect("local addr").port());

        let server_msg = b"inbound-while-writer-busy";
        let server = thread::spawn(move || {
            let (tcp, _) = listener.accept().expect("server accept");
            let conn = rustls::ServerConnection::new(server_config).expect("server connection");
            let mut tls = rustls::StreamOwned::new(conn, tcp);
            tls.write_all(server_msg).expect("server write");
            tls.flush().expect("server flush");
            tls.conn.send_close_notify();
            let _ = tls.flush();
        });

        let stream = connect_with_io(
            "localhost",
            port,
            TLS_TRUST_PEM,
            ca_pem.as_bytes(),
            3_000,
            1_000,
        );
        assert!(!stream.is_null(), "connect failed: {}", last_error_string());

        // Hold `write_io` AND mark `has_pending_write = true` (simulating an
        // active writer flushing outbound ciphertext). `hew_tls_read` must not
        // block on `write_io` and must read the server's inbound record promptly.
        // SAFETY: `stream` is live.
        let inner = unsafe { &(*stream).inner };
        let write_guard = inner.write_io.lock().expect("lock write_io");
        inner.has_pending_write.store(true, Ordering::Release);

        let mut status = -1;
        // SAFETY: `stream` is live.
        let reply = unsafe { hew_tls_read(stream, 64, &raw mut status) };

        inner.has_pending_write.store(false, Ordering::Release);
        drop(write_guard);

        assert_eq!(status, TLS_STATUS_SUCCESS, "{}", last_error_string());
        assert_eq!(vec_bytes(&reply), server_msg);
        free_vec(&reply);

        // SAFETY: releases the single owner.
        unsafe { hew_tls_close(stream) };
        server.join().expect("server thread");
    }
}
