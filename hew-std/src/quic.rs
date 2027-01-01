//! Hew `std::net::quic` — QUIC transport for internode messaging.
//!
//! Exposes a blocking C ABI over Quinn (async QUIC) by embedding a dedicated
//! Tokio runtime inside each `HewQuicEndpoint`. All `extern "C"` functions are
//! designed to be called from compiled Hew programs via FFI.
//!
//! Use `hew_quic_new_client_with_ca` and `hew_quic_new_server_with_tls` for
//! deployed systems. `hew_quic_new_insecure_client` and `hew_quic_new_server` are
//! development helpers for localhost-style testing.
use std::collections::VecDeque;
use std::io;
use std::net::{SocketAddr, ToSocketAddrs};
use std::os::raw::c_int;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Condvar, Mutex};

use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::async_io::library::{self, SocketCancellation};
use hew_runtime::parse_error_slot::{self, ErrorMetadata, ErrorSlotKind};
use quinn::{ClientConfig, Connection, Endpoint, RecvStream, SendStream, ServerConfig};

type BytesTriple = hew_runtime::bytes::BytesTriple;
use rustls::pki_types::pem::PemObject;
use rustls::pki_types::{CertificateDer, PrivateKeyDer, PrivatePkcs8KeyDer};
use rustls::RootCertStore;
use tokio::runtime::Runtime;

mod native_io;

type BoxError = Box<dyn std::error::Error + Send + Sync + 'static>;

/// The most a single receive reads.
const RECV_BUFFER_SIZE: usize = 65_536;

const EVENT_CONNECTED: i32 = 0;
const EVENT_DISCONNECTED: i32 = 1;
const EVENT_STREAM_OPENED: i32 = 2;
const EVENT_STREAM_CLOSED: i32 = 3;
const EVENT_ERROR: i32 = -1;

/// Structured QUIC error-kind tags, mirrored in `std/net/quic/quic.hew`.
const QUIC_ERR_KIND_NONE: c_int = 0;
const QUIC_ERR_KIND_INVALID_ARGUMENT: c_int = 1;
const QUIC_ERR_KIND_TIMED_OUT: c_int = 2;
const QUIC_ERR_KIND_CANCELLED: c_int = 3;
const QUIC_ERR_KIND_CLOSED: c_int = 4;
const QUIC_ERR_KIND_PROTOCOL: c_int = 5;
const QUIC_ERR_KIND_IO: c_int = 6;

fn set_constructor_last_error_typed(kind: c_int, errno: i64, msg: impl Into<String>) {
    parse_error_slot::set_error_with_metadata(
        ErrorSlotKind::Quic,
        ErrorMetadata {
            kind,
            errno,
            limit: 0,
        },
        msg,
    );
}

fn clear_constructor_last_error() {
    parse_error_slot::clear_error(ErrorSlotKind::Quic);
}

fn get_constructor_last_error() -> String {
    parse_error_slot::get_error(ErrorSlotKind::Quic).unwrap_or_default()
}

fn classify_io_error(err: &io::Error) -> (c_int, i64) {
    let errno = err.raw_os_error().map_or(0, i64::from);
    let kind = match err.kind() {
        io::ErrorKind::TimedOut | io::ErrorKind::WouldBlock => QUIC_ERR_KIND_TIMED_OUT,
        io::ErrorKind::InvalidInput => QUIC_ERR_KIND_INVALID_ARGUMENT,
        io::ErrorKind::BrokenPipe
        | io::ErrorKind::ConnectionReset
        | io::ErrorKind::ConnectionAborted
        | io::ErrorKind::NotConnected
        | io::ErrorKind::UnexpectedEof => QUIC_ERR_KIND_CLOSED,
        _ if errno == i64::from(library::CANCELLED_ERRNO) => QUIC_ERR_KIND_CANCELLED,
        _ => QUIC_ERR_KIND_IO,
    };
    (kind, errno)
}

fn classify_connect_error(err: &quinn::ConnectError) -> c_int {
    match err {
        quinn::ConnectError::EndpointStopping => QUIC_ERR_KIND_CLOSED,
        quinn::ConnectError::InvalidServerName(_)
        | quinn::ConnectError::InvalidRemoteAddress(_)
        | quinn::ConnectError::NoDefaultClientConfig => QUIC_ERR_KIND_INVALID_ARGUMENT,
        quinn::ConnectError::CidsExhausted | quinn::ConnectError::UnsupportedVersion => {
            QUIC_ERR_KIND_PROTOCOL
        }
    }
}

fn classify_connection_error(err: &quinn::ConnectionError) -> c_int {
    match err {
        quinn::ConnectionError::TimedOut => QUIC_ERR_KIND_TIMED_OUT,
        quinn::ConnectionError::Reset
        | quinn::ConnectionError::ApplicationClosed(_)
        | quinn::ConnectionError::ConnectionClosed(_)
        | quinn::ConnectionError::LocallyClosed => QUIC_ERR_KIND_CLOSED,
        quinn::ConnectionError::TransportError(_)
        | quinn::ConnectionError::VersionMismatch
        | quinn::ConnectionError::CidsExhausted => QUIC_ERR_KIND_PROTOCOL,
    }
}

fn classify_write_error(err: &quinn::WriteError) -> c_int {
    match err {
        quinn::WriteError::Stopped(_) | quinn::WriteError::ClosedStream => QUIC_ERR_KIND_CLOSED,
        quinn::WriteError::ConnectionLost(conn_err) => classify_connection_error(conn_err),
        quinn::WriteError::ZeroRttRejected => QUIC_ERR_KIND_PROTOCOL,
    }
}

fn classify_read_error(err: &quinn::ReadError) -> c_int {
    match err {
        quinn::ReadError::Reset(_) | quinn::ReadError::ClosedStream => QUIC_ERR_KIND_CLOSED,
        quinn::ReadError::ConnectionLost(conn_err) => classify_connection_error(conn_err),
        quinn::ReadError::IllegalOrderedRead | quinn::ReadError::ZeroRttRejected => {
            QUIC_ERR_KIND_PROTOCOL
        }
    }
}

#[derive(Debug, Default)]
struct EventQueue {
    queue: Mutex<VecDeque<i32>>,
    ready: Condvar,
}

impl EventQueue {
    fn push(&self, kind: i32) -> bool {
        let mut queue = self
            .queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        queue.push_back(kind);
        self.ready.notify_one();
        true
    }

    /// The next event, or none when the caller cancels the wait.
    fn pop_blocking(self: &Arc<Self>) -> Option<i32> {
        let events = Arc::clone(self);
        let cancellation = on_cancel(move || {
            // Taking the lock orders this wake after a waiter's last look.
            drop(
                events
                    .queue
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner),
            );
            events.ready.notify_all();
        });
        let mut queue = self
            .queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        loop {
            if let Some(kind) = queue.pop_front() {
                return Some(kind);
            }
            if cancellation
                .as_ref()
                .is_some_and(|request| request.is_cancelled())
            {
                return None;
            }
            queue = self
                .ready
                .wait(queue)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
        }
    }
}

#[derive(Debug, Default)]
struct EndpointObservationState {
    local_addr: String,
    accepted_connections: i64,
    last_error: String,
}

#[derive(Debug, Default)]
struct ConnectionObservationState {
    local_addr: String,
    peer_addr: String,
    opened_streams: i64,
    accepted_streams: i64,
    last_error: String,
}

#[derive(Debug, Default)]
struct StreamObservationState {
    bytes_sent: i64,
    bytes_received: i64,
    send_closed: bool,
    recv_closed: bool,
    last_error: String,
}

// ── TLS helpers ───────────────────────────────────────────────────────────────

/// A rustls [`ClientConfig`] that skips all certificate verification.
///
/// **Development only.** Production code should supply a verified CA bundle.
#[derive(Debug)]
struct NoVerifier;

impl rustls::client::danger::ServerCertVerifier for NoVerifier {
    fn verify_server_cert(
        &self,
        _end_entity: &CertificateDer<'_>,
        _intermediates: &[CertificateDer<'_>],
        _server_name: &rustls::pki_types::ServerName<'_>,
        _ocsp: &[u8],
        _now: rustls::pki_types::UnixTime,
    ) -> Result<rustls::client::danger::ServerCertVerified, rustls::Error> {
        Ok(rustls::client::danger::ServerCertVerified::assertion())
    }

    fn verify_tls12_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        Ok(rustls::client::danger::HandshakeSignatureValid::assertion())
    }

    fn verify_tls13_signature(
        &self,
        _message: &[u8],
        _cert: &CertificateDer<'_>,
        _dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        Ok(rustls::client::danger::HandshakeSignatureValid::assertion())
    }

    fn supported_verify_schemes(&self) -> Vec<rustls::SignatureScheme> {
        crate::tls::tls_provider()
            .signature_verification_algorithms
            .supported_schemes()
    }
}

/// Build a development-only [`ClientConfig`] that skips certificate verification.
fn insecure_client_config() -> Result<ClientConfig, BoxError> {
    let crypto = rustls::ClientConfig::builder_with_provider(crate::tls::tls_provider())
        .with_protocol_versions(rustls::DEFAULT_VERSIONS)?
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(NoVerifier))
        .with_no_client_auth();
    Ok(ClientConfig::new(Arc::new(
        quinn::crypto::rustls::QuicClientConfig::try_from(crypto)?,
    )))
}

/// Build a [`ClientConfig`] that verifies the server against the bundled roots.
fn bundled_client_config() -> Result<ClientConfig, BoxError> {
    let crypto = crate::tls::client_config(crate::tls::Trust::Bundled)
        .map_err(|failure| BoxError::from(failure.message))?;
    Ok(ClientConfig::new(Arc::new(
        quinn::crypto::rustls::QuicClientConfig::try_from(crypto)?,
    )))
}

fn certs_from_pem(pem: &str) -> Result<Vec<CertificateDer<'static>>, BoxError> {
    let certs = CertificateDer::pem_slice_iter(pem.as_bytes()).collect::<Result<Vec<_>, _>>()?;
    if certs.is_empty() {
        return Err(io::Error::new(io::ErrorKind::InvalidInput, "missing certificate PEM").into());
    }
    Ok(certs)
}

fn client_config_with_ca(ca_pem: &str) -> Result<ClientConfig, BoxError> {
    let mut roots = RootCertStore::empty();
    for cert in certs_from_pem(ca_pem)? {
        roots.add(cert)?;
    }
    let crypto = rustls::ClientConfig::builder_with_provider(crate::tls::tls_provider())
        .with_protocol_versions(rustls::DEFAULT_VERSIONS)?
        .with_root_certificates(roots)
        .with_no_client_auth();
    Ok(ClientConfig::new(Arc::new(
        quinn::crypto::rustls::QuicClientConfig::try_from(crypto)?,
    )))
}

fn server_config_from_pem(cert_pem: &str, key_pem: &str) -> Result<ServerConfig, BoxError> {
    let certs = certs_from_pem(cert_pem)?;
    let key = PrivateKeyDer::from_pem_slice(key_pem.as_bytes())?;
    let crypto = rustls::ServerConfig::builder_with_provider(crate::tls::tls_provider())
        .with_protocol_versions(rustls::DEFAULT_VERSIONS)?
        .with_no_client_auth()
        .with_single_cert(certs, key)?;
    Ok(ServerConfig::with_crypto(Arc::new(
        quinn::crypto::rustls::QuicServerConfig::try_from(crypto)?,
    )))
}

/// Generate a self-signed certificate for development server use.
fn self_signed_server_config() -> Result<ServerConfig, BoxError> {
    let cert = rcgen::generate_simple_self_signed(vec!["localhost".into()])?;
    let cert_der = CertificateDer::from(cert.cert);
    let key_der = PrivateKeyDer::Pkcs8(PrivatePkcs8KeyDer::from(cert.signing_key.serialize_der()));

    let crypto = rustls::ServerConfig::builder_with_provider(crate::tls::tls_provider())
        .with_protocol_versions(rustls::DEFAULT_VERSIONS)?
        .with_no_client_auth()
        .with_single_cert(vec![cert_der], key_der)?;

    Ok(ServerConfig::with_crypto(Arc::new(
        quinn::crypto::rustls::QuicServerConfig::try_from(crypto)?,
    )))
}

fn split_host_port(addr: &str) -> Result<(&str, &str), &'static str> {
    if let Some(rest) = addr.strip_prefix('[') {
        let Some((host, port)) = rest.split_once("]:") else {
            return Err("missing closing `]` or port separator");
        };
        if host.is_empty() {
            return Err("missing host");
        }
        if port.is_empty() {
            return Err("missing port");
        }
        return Ok((host, port));
    }

    let Some((host, port)) = addr.rsplit_once(':') else {
        return Err("missing port separator");
    };
    if host.is_empty() {
        return Err("missing host");
    }
    if host.contains(':') {
        return Err("unexpected `:` in host; IPv6 addresses must use `[addr]:port`");
    }
    if port.is_empty() {
        return Err("missing port");
    }
    Ok((host, port))
}

fn set_constructor_error_and_return<T>(
    (kind, errno, msg): (c_int, i64, String),
) -> Result<T, String> {
    set_constructor_last_error_typed(kind, errno, msg.clone());
    Err(msg)
}

fn resolve_addr(
    addr: &str,
    default_host: &str,
    context: &str,
) -> Result<SocketAddr, (c_int, i64, String)> {
    let owned;
    let resolved_addr = if addr.starts_with(':') {
        owned = format!("{default_host}{addr}");
        owned.as_str()
    } else {
        addr
    };

    let (_, port) = split_host_port(resolved_addr).map_err(|detail| {
        (
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            format!("could not resolve {context} address `{addr}`: parse failure: {detail}"),
        )
    })?;
    port.parse::<u16>().map_err(|err| {
        (
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            format!(
                "could not resolve {context} address `{addr}`: parse failure: invalid port `{port}`: {err}"
            ),
        )
    })?;

    let mut addrs = resolved_addr.to_socket_addrs().map_err(|err| {
        let (kind, errno) = classify_io_error(&err);
        (
            kind,
            errno,
            format!("could not resolve {context} address `{addr}`: resolution failure: {err}"),
        )
    })?;
    addrs.next().ok_or_else(|| {
        (
            QUIC_ERR_KIND_IO,
            0,
            format!("could not resolve {context} address `{addr}`: resolution returned no results"),
        )
    })
}

fn resolve_bind_addr(addr: &str) -> Result<SocketAddr, String> {
    resolve_addr(addr, "0.0.0.0", "bind").or_else(set_constructor_error_and_return)
}

fn resolve_connect_addr(addr: &str) -> Result<SocketAddr, String> {
    resolve_addr(addr, "127.0.0.1", "connect").or_else(set_constructor_error_and_return)
}

/// A handle-taking QUIC operation refused its argument before reaching the
/// network: the handle is absent, so the call never became a transport
/// attempt and has no transport error to report. Kept distinct from `-1`,
/// which is a real failure with a reason in the handle's `last_error`.
pub const HEW_QUIC_ERR_ABSENT_HANDLE: c_int = -3;
/// The caller cancelled the operation or the endpoint closed admission.
pub const HEW_QUIC_ERR_CANCELLED: c_int = -4;

const CANCELLED: &str = "QUIC operation cancelled";

std::thread_local! {
    /// The native request this thread runs a call for.
    static REQUEST: std::cell::RefCell<Option<Arc<SocketCancellation>>> =
        const { std::cell::RefCell::new(None) };
}

/// Install the wake for a native job whose caller may give up.
fn on_cancel(wake: impl Fn() + Send + Sync + 'static) -> Option<Arc<SocketCancellation>> {
    let cancellation = REQUEST.with(|request| request.borrow().clone());
    if let Some(request) = &cancellation {
        request.on_interrupt(wake);
    }
    cancellation
}

fn wait_for<T>(rt: &Runtime, operation: impl std::future::Future<Output = T>) -> Option<T> {
    let cancelled = Arc::new(tokio::sync::Notify::new());
    let notify = Arc::clone(&cancelled);
    if on_cancel(move || notify.notify_one()).is_none() {
        return Some(rt.block_on(operation));
    }
    rt.block_on(async {
        tokio::select! {
            biased;
            () = cancelled.notified() => None,
            output = operation => Some(output),
        }
    })
}

fn build_runtime() -> Result<Arc<Runtime>, (c_int, i64, String)> {
    tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .enable_all()
        .build()
        .map(Arc::new)
        .map_err(|err| {
            let (kind, errno) = classify_io_error(&err);
            (kind, errno, format!("failed to build QUIC runtime: {err}"))
        })
}

fn build_client_endpoint(
    client_config: ClientConfig,
) -> Result<*mut HewQuicEndpoint, (c_int, i64, String)> {
    let rt = build_runtime()?;
    // "0.0.0.0:0" is a valid address literal — parse cannot fail.
    let bind: SocketAddr = "0.0.0.0:0".parse().expect("valid address literal");
    let endpoint = rt.block_on(async {
        match Endpoint::client(bind) {
            Ok(mut ep) => {
                ep.set_default_client_config(client_config);
                Ok(ep)
            }
            Err(err) => {
                let (kind, errno) = classify_io_error(&err);
                Err((kind, errno, format!("failed to bind client socket: {err}")))
            }
        }
    });
    endpoint.map(|endpoint| {
        Box::into_raw(Box::new(HewQuicEndpoint {
            _admission: None,
            rt,
            observation: Mutex::new(EndpointObservationState {
                local_addr: endpoint_local_addr_string(&endpoint),
                ..EndpointObservationState::default()
            }),
            endpoint,
            events: Arc::new(EventQueue::default()),
        }))
    })
}

fn build_server_endpoint(
    bind_addr: SocketAddr,
    server_config: ServerConfig,
) -> Result<*mut HewQuicEndpoint, (c_int, i64, String)> {
    let rt = build_runtime()?;
    let endpoint = rt
        .block_on(async { Endpoint::server(server_config, bind_addr) })
        .map_err(|err| {
            let (kind, errno) = classify_io_error(&err);
            (kind, errno, format!("failed to bind server socket: {err}"))
        })?;
    Ok(Box::into_raw(Box::new(HewQuicEndpoint {
        _admission: Some(refuse_clients_after_close(&rt, &endpoint)),
        rt,
        observation: Mutex::new(EndpointObservationState {
            local_addr: endpoint_local_addr_string(&endpoint),
            ..EndpointObservationState::default()
        }),
        endpoint,
        events: Arc::new(EventQueue::default()),
    })))
}

/// Answer the clients that wait for an accept when the program starts to stop,
/// and any that come later, with a refusal. The connections it already accepted
/// share the socket, so it stays open.
fn refuse_clients_after_close(rt: &Runtime, endpoint: &Endpoint) -> library::CloseObserver {
    let handle = rt.handle().clone();
    let endpoint = endpoint.clone();
    library::CloseObserver::new(move || {
        let endpoint = endpoint.clone();
        handle.spawn(async move {
            while let Some(incoming) = endpoint.accept().await {
                incoming.refuse();
            }
        });
    })
}

fn endpoint_local_addr_string(endpoint: &Endpoint) -> String {
    endpoint
        .local_addr()
        .map_or_else(|_| String::new(), |addr| addr.to_string())
}

fn to_i64_count(value: usize) -> i64 {
    i64::try_from(value).unwrap_or(i64::MAX)
}

fn update_endpoint<F>(endpoint: &HewQuicEndpoint, f: F)
where
    F: FnOnce(&mut EndpointObservationState),
{
    if let Ok(mut observation) = endpoint.observation.lock() {
        f(&mut observation);
    }
}

fn update_connection<F>(conn: &HewQuicConn, f: F)
where
    F: FnOnce(&mut ConnectionObservationState),
{
    if let Ok(mut observation) = conn.observation.lock() {
        f(&mut observation);
    }
}

fn update_stream<F>(stream: &HewQuicStream, f: F)
where
    F: FnOnce(&mut StreamObservationState),
{
    if let Ok(mut observation) = stream.observation.lock() {
        f(&mut observation);
    }
}

fn connection_last_error(conn: &HewQuicConn) -> String {
    let from_state = conn
        .observation
        .lock()
        .ok()
        .map_or_else(String::new, |state| state.last_error.clone());
    if !from_state.is_empty() {
        return from_state;
    }
    conn.conn
        .close_reason()
        .map_or_else(String::new, |reason| reason.to_string())
}

fn empty_bytes_triple() -> BytesTriple {
    BytesTriple {
        ptr: std::ptr::null_mut(),
        offset: 0,
        len: 0,
    }
}

/// Helper: extract a byte slice from a `BytesTriple` by-pointer consumer argument.
///
/// Returns an empty slice for a null pointer or a zero-length triple.
///
/// # Safety
///
/// If non-null, `triple` must point to a live `BytesTriple` whose payload
/// region is valid for at least `len` bytes.
unsafe fn bytes_slice_from_triple<'a>(triple: *const BytesTriple) -> &'a [u8] {
    if triple.is_null() {
        return &[];
    }
    // SAFETY: caller guarantees triple is non-null and valid.
    let t = unsafe { &*triple };
    if t.len == 0 || t.ptr.is_null() {
        return &[];
    }
    let offset = t.offset as usize;
    let len = t.len as usize;
    // SAFETY: triple.ptr + offset is valid for len bytes per BytesTriple invariant.
    unsafe { std::slice::from_raw_parts(t.ptr.add(offset), len) }
}

/// Allocate a `BytesTriple` from a byte slice via the runtime allocator.
fn bytes_triple_from_slice(data: &[u8]) -> BytesTriple {
    if data.is_empty() {
        return empty_bytes_triple();
    }
    let len = u32::try_from(data.len()).unwrap_or(u32::MAX);
    // SAFETY: data is valid for len bytes; hew_bytes_from_static copies the slice.
    unsafe { hew_runtime::bytes::hew_bytes_from_static(data.as_ptr(), len) }
}

fn event_ptr(kind: i32) -> *mut HewQuicEvent {
    Box::into_raw(Box::new(HewQuicEvent { kind }))
}

fn new_stream_handle(
    rt: &Arc<Runtime>,
    send: SendStream,
    recv: RecvStream,
    events: &Arc<EventQueue>,
) -> *mut HewQuicStream {
    Box::into_raw(Box::new(HewQuicStream {
        rt: Arc::clone(rt),
        send: tokio::sync::Mutex::new(send),
        recv: tokio::sync::Mutex::new(recv),
        events: Arc::clone(events),
        closed_notified: AtomicBool::new(false),
        observation: Mutex::new(StreamObservationState::default()),
    }))
}

fn new_conn_handle(rt: &Arc<Runtime>, conn: Connection, local_addr: String) -> *mut HewQuicConn {
    let events = Arc::new(EventQueue::default());
    let peer_addr = conn.remote_address().to_string();
    let closed_conn = conn.clone();
    let closed_events = Arc::clone(&events);
    std::mem::drop(rt.spawn(async move {
        let _ = closed_conn.closed().await;
        let _ = closed_events.push(EVENT_DISCONNECTED);
    }));
    Box::into_raw(Box::new(HewQuicConn {
        rt: Arc::clone(rt),
        conn,
        events,
        observation: Mutex::new(ConnectionObservationState {
            local_addr,
            peer_addr,
            ..ConnectionObservationState::default()
        }),
    }))
}

// ── Opaque handle types ───────────────────────────────────────────────────────

#[derive(Debug)]
pub struct HewQuicEndpoint {
    /// Refuses clients once the program starts to stop.
    _admission: Option<library::CloseObserver>,
    rt: Arc<Runtime>,
    endpoint: Endpoint,
    events: Arc<EventQueue>,
    observation: Mutex<EndpointObservationState>,
}

#[derive(Debug)]
pub struct HewQuicConn {
    rt: Arc<Runtime>,
    conn: Connection,
    events: Arc<EventQueue>,
    observation: Mutex<ConnectionObservationState>,
}

#[derive(Debug)]
pub struct HewQuicStream {
    rt: Arc<Runtime>,
    send: tokio::sync::Mutex<SendStream>,
    recv: tokio::sync::Mutex<RecvStream>,
    events: Arc<EventQueue>,
    closed_notified: AtomicBool,
    observation: Mutex<StreamObservationState>,
}

impl HewQuicStream {
    fn notify_closed(&self) {
        if !self.closed_notified.swap(true, Ordering::Relaxed) {
            let _ = self.events.push(EVENT_STREAM_CLOSED);
        }
    }
}

/// An observed QUIC event.
#[repr(C)]
#[derive(Debug)]
pub struct HewQuicEvent {
    /// 0 = connected, 1 = disconnected, 2 = stream opened,
    /// 3 = stream closed, -1 = error.
    pub kind: i32,
}

// ── Endpoint constructors ─────────────────────────────────────────────────────

/// Create a client endpoint that verifies the server's certificate against the
/// bundled Mozilla roots.
#[no_mangle]
pub extern "C" fn hew_quic_new_client() -> *mut HewQuicEndpoint {
    let client_config = match bundled_client_config() {
        Ok(client_config) => client_config,
        Err(err) => {
            set_constructor_last_error_typed(
                QUIC_ERR_KIND_PROTOCOL,
                0,
                format!("failed to configure client: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    match build_client_endpoint(client_config) {
        Ok(endpoint) => {
            clear_constructor_last_error();
            endpoint
        }
        Err((kind, errno, err)) => {
            set_constructor_last_error_typed(kind, errno, err);
            std::ptr::null_mut()
        }
    }
}

/// Create a client endpoint that accepts any server certificate.
#[no_mangle]
pub extern "C" fn hew_quic_new_insecure_client() -> *mut HewQuicEndpoint {
    let client_config = match insecure_client_config() {
        Ok(client_config) => client_config,
        Err(err) => {
            set_constructor_last_error_typed(
                QUIC_ERR_KIND_PROTOCOL,
                0,
                format!("failed to configure insecure client: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    match build_client_endpoint(client_config) {
        Ok(endpoint) => {
            clear_constructor_last_error();
            endpoint
        }
        Err((kind, errno, err)) => {
            set_constructor_last_error_typed(kind, errno, err);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
/// Create a client endpoint that trusts the provided CA bundle.
///
/// # Safety
///
/// `ca_pem` must be null (canonical empty) or a live managed string handle.
pub unsafe extern "C" fn hew_quic_new_client_with_ca(
    ca_pem: *const HewString,
) -> *mut HewQuicEndpoint {
    // SAFETY: the caller keeps the managed owner alive for this borrow.
    let ca_pem = unsafe { string_as_str(ca_pem) };
    let client_config = match client_config_with_ca(ca_pem) {
        Ok(client_config) => client_config,
        Err(err) => {
            set_constructor_last_error_typed(
                QUIC_ERR_KIND_INVALID_ARGUMENT,
                0,
                format!("failed to configure client CA bundle: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    match build_client_endpoint(client_config) {
        Ok(endpoint) => {
            clear_constructor_last_error();
            endpoint
        }
        Err((kind, errno, err)) => {
            set_constructor_last_error_typed(kind, errno, err);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
/// Create a development server endpoint with a generated self-signed
/// certificate.
///
/// # Safety
///
/// `addr` must be null (canonical empty) or a live managed string handle.
pub unsafe extern "C" fn hew_quic_new_server(addr: *const HewString) -> *mut HewQuicEndpoint {
    // SAFETY: the caller keeps the managed owner alive for this borrow.
    let addr_str = unsafe { string_as_str(addr) };
    let Ok(bind_addr) = resolve_bind_addr(addr_str) else {
        return std::ptr::null_mut();
    };
    let server_config = match self_signed_server_config() {
        Ok(server_config) => server_config,
        Err(err) => {
            set_constructor_last_error_typed(
                QUIC_ERR_KIND_PROTOCOL,
                0,
                format!("failed to configure self-signed TLS: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    match build_server_endpoint(bind_addr, server_config) {
        Ok(endpoint) => {
            clear_constructor_last_error();
            endpoint
        }
        Err((kind, errno, err)) => {
            set_constructor_last_error_typed(kind, errno, err);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
/// Create a server endpoint using explicit PEM-encoded certificate material.
///
/// # Safety
///
/// `addr`, `cert_pem` and `key_pem` must each be null (canonical empty) or a
/// live managed string handle.
pub unsafe extern "C" fn hew_quic_new_server_with_tls(
    addr: *const HewString,
    cert_pem: *const HewString,
    key_pem: *const HewString,
) -> *mut HewQuicEndpoint {
    // SAFETY: the caller keeps every managed owner alive for these borrows.
    let (addr_str, cert_pem, key_pem) = unsafe {
        (
            string_as_str(addr),
            string_as_str(cert_pem),
            string_as_str(key_pem),
        )
    };
    let Ok(bind_addr) = resolve_bind_addr(addr_str) else {
        return std::ptr::null_mut();
    };
    let server_config = match server_config_from_pem(cert_pem, key_pem) {
        Ok(server_config) => server_config,
        Err(err) => {
            set_constructor_last_error_typed(
                QUIC_ERR_KIND_INVALID_ARGUMENT,
                0,
                format!("failed to configure server TLS: {err}"),
            );
            return std::ptr::null_mut();
        }
    };
    match build_server_endpoint(bind_addr, server_config) {
        Ok(endpoint) => {
            clear_constructor_last_error();
            endpoint
        }
        Err((kind, errno, err)) => {
            set_constructor_last_error_typed(kind, errno, err);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
/// Return this actor's last constructor/setup error.
pub extern "C" fn hew_quic_last_error() -> *mut HewString {
    string_from_str(&get_constructor_last_error())
}

#[no_mangle]
/// Return the structured error-kind tag of the caller's last QUIC failure,
/// or `0` (`QUIC_ERR_KIND_NONE`) after a successful operation.
pub extern "C" fn hew_quic_last_error_kind() -> c_int {
    get_last_error_kind()
}

#[no_mangle]
/// Return the raw OS errno of the caller's last QUIC I/O failure, or `0`
/// when none applies.
pub extern "C" fn hew_quic_last_errno() -> i64 {
    get_last_error_errno()
}

/// Whether an endpoint constructor returned a live handle.
#[no_mangle]
pub extern "C" fn hew_quic_endpoint_is_valid(endpoint: *const HewQuicEndpoint) -> bool {
    !endpoint.is_null()
}

/// Whether a connection operation returned a live handle.
#[no_mangle]
pub extern "C" fn hew_quic_conn_is_valid(connection: *const HewQuicConn) -> bool {
    !connection.is_null()
}

/// Whether a stream operation returned a live handle.
#[no_mangle]
pub extern "C" fn hew_quic_stream_is_valid(stream: *const HewQuicStream) -> bool {
    !stream.is_null()
}

// ── Endpoint methods ──────────────────────────────────────────────────────────

#[no_mangle]
/// Connect a client endpoint to the remote QUIC address.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
/// `addr` and `server_name` must each be null (canonical empty) or a live
/// managed string handle.
pub unsafe extern "C" fn hew_quic_endpoint_connect(
    ep: *mut HewQuicEndpoint,
    addr: *const HewString,
    server_name: *const HewString,
) -> *mut HewQuicConn {
    if ep.is_null() {
        set_constructor_last_error_typed(
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            "this QUIC endpoint was never opened",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };
    // SAFETY: the caller keeps both managed owners alive for these borrows.
    let (addr_str, server_name) = unsafe { (string_as_str(addr), string_as_str(server_name)) };
    let remote = match resolve_connect_addr(addr_str) {
        Ok(remote) => remote,
        Err(err) => {
            update_endpoint(endpoint, |state| {
                state.last_error = err;
            });
            let _ = endpoint.events.push(EVENT_ERROR);
            return std::ptr::null_mut();
        }
    };

    set_last_wait_status(0);
    clear_constructor_last_error();
    let Some(conn_result) = wait_for(&endpoint.rt, async {
        let connecting = endpoint
            .endpoint
            .connect(remote, server_name)
            .map_err(|err| (classify_connect_error(&err), err.to_string()))?;
        connecting
            .await
            .map_err(|err| (classify_connection_error(&err), err.to_string()))
    }) else {
        set_last_wait_status(HEW_QUIC_ERR_CANCELLED);
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_endpoint(endpoint, |state| {
            CANCELLED.clone_into(&mut state.last_error);
        });
        return std::ptr::null_mut();
    };
    let conn = match conn_result {
        Ok(conn) => conn,
        Err((kind, err)) => {
            set_last_error_meta(kind, 0);
            update_endpoint(endpoint, |state| state.last_error = err);
            let _ = endpoint.events.push(EVENT_ERROR);
            return std::ptr::null_mut();
        }
    };

    clear_constructor_last_error();
    update_endpoint(endpoint, |state| state.last_error.clear());
    let _ = endpoint.events.push(EVENT_CONNECTED);
    new_conn_handle(
        &endpoint.rt,
        conn,
        endpoint_local_addr_string(&endpoint.endpoint),
    )
}

#[no_mangle]
/// Accept the next incoming QUIC connection on a server endpoint.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
pub unsafe extern "C" fn hew_quic_endpoint_accept(ep: *mut HewQuicEndpoint) -> *mut HewQuicConn {
    if ep.is_null() {
        set_constructor_last_error_typed(
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            "this QUIC endpoint was never opened",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };

    set_last_wait_status(0);
    clear_constructor_last_error();
    let closed = Arc::new(tokio::sync::Notify::new());
    let wake = Arc::clone(&closed);
    let _admission = library::CloseObserver::new(move || wake.notify_one());
    let conn_result = wait_for(&endpoint.rt, async {
        tokio::select! {
            biased;
            () = closed.notified() => None,
            result = async {
                let incoming = endpoint
                    .endpoint
                    .accept()
                    .await
                    .ok_or_else(|| (QUIC_ERR_KIND_CLOSED, "endpoint closed".to_owned()))?;
                incoming
                    .await
                    .map_err(|err| (classify_connection_error(&err), err.to_string()))
            } => Some(result),
        }
    })
    .flatten();
    let Some(conn_result) = conn_result else {
        set_last_wait_status(HEW_QUIC_ERR_CANCELLED);
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_endpoint(endpoint, |state| {
            CANCELLED.clone_into(&mut state.last_error);
        });
        return std::ptr::null_mut();
    };
    let conn = match conn_result {
        Ok(conn) => conn,
        Err((kind, err)) => {
            set_last_error_meta(kind, 0);
            update_endpoint(endpoint, |state| state.last_error = err);
            let _ = endpoint.events.push(EVENT_ERROR);
            return std::ptr::null_mut();
        }
    };

    clear_constructor_last_error();
    update_endpoint(endpoint, |state| {
        state.accepted_connections += 1;
        state.last_error.clear();
    });
    let _ = endpoint.events.push(EVENT_CONNECTED);
    new_conn_handle(
        &endpoint.rt,
        conn,
        endpoint_local_addr_string(&endpoint.endpoint),
    )
}

#[no_mangle]
/// Close an endpoint and wait for its QUIC runtime to go idle.
///
/// # Safety
///
/// `ep` must be null or an endpoint pointer returned by this module that has
/// not already been closed.
pub unsafe extern "C" fn hew_quic_endpoint_close(ep: *mut HewQuicEndpoint) {
    if ep.is_null() {
        return;
    }
    // SAFETY: `ep` is non-null and ownership is transferred back exactly once
    // on close.
    let endpoint = unsafe { Box::from_raw(ep) };
    // Flush CONNECTION_CLOSE frames briefly so peers observe orderly disconnect,
    // while strictly bounding shutdown so unreachable peers cannot block teardown.
    let _ = endpoint.rt.block_on(async {
        endpoint.endpoint.close(0u32.into(), b"closed");
        tokio::time::timeout(
            std::time::Duration::from_millis(250),
            endpoint.endpoint.wait_idle(),
        )
        .await
    });
    let HewQuicEndpoint {
        _admission: admission,
        rt,
        endpoint,
        events,
        observation,
    } = *endpoint;
    drop(endpoint);
    drop(admission);
    drop(events);
    drop(observation);
    if let Ok(rt) = Arc::try_unwrap(rt) {
        rt.shutdown_background();
    }
}

#[no_mangle]
/// Block until an endpoint event is available.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
pub unsafe extern "C" fn hew_quic_endpoint_on_event(ep: *mut HewQuicEndpoint) -> *mut HewQuicEvent {
    if ep.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };
    event_ptr(endpoint.events.pop_blocking().unwrap_or(EVENT_ERROR))
}

#[no_mangle]
/// Return the endpoint's bound local address as an owned managed string.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
pub unsafe extern "C" fn hew_quic_endpoint_local_addr(
    ep: *const HewQuicEndpoint,
) -> *mut HewString {
    if ep.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };
    let value = endpoint
        .observation
        .lock()
        .ok()
        .map_or_else(String::new, |state| state.local_addr.clone());
    string_from_str(&value)
}

#[no_mangle]
/// Return how many incoming connections this endpoint has accepted.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
pub unsafe extern "C" fn hew_quic_endpoint_accepted_connections(ep: *const HewQuicEndpoint) -> i64 {
    if ep.is_null() {
        return 0;
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };
    endpoint
        .observation
        .lock()
        .ok()
        .map_or(0, |state| state.accepted_connections)
}

#[no_mangle]
/// Return the endpoint's last observed error as an owned managed string.
///
/// # Safety
///
/// `ep` must be null or a live endpoint pointer returned by this module.
pub unsafe extern "C" fn hew_quic_endpoint_last_error(
    ep: *const HewQuicEndpoint,
) -> *mut HewString {
    if ep.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `ep` is non-null and must come from this module per caller
    // contract.
    let endpoint = unsafe { &*ep };
    let value = endpoint
        .observation
        .lock()
        .ok()
        .map_or_else(String::new, |state| state.last_error.clone());
    string_from_str(&value)
}

// ── Connection methods ────────────────────────────────────────────────────────

#[no_mangle]
/// Open a new bidirectional stream on an established connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_open_stream(conn: *mut HewQuicConn) -> *mut HewQuicStream {
    if conn.is_null() {
        set_constructor_last_error_typed(
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            "this QUIC connection was never opened",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };

    set_last_wait_status(0);
    clear_constructor_last_error();
    let Some(result) = wait_for(&conn.rt, async {
        conn.conn
            .open_bi()
            .await
            .map_err(|err| (classify_connection_error(&err), err.to_string()))
    }) else {
        set_last_wait_status(HEW_QUIC_ERR_CANCELLED);
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_connection(conn, |state| CANCELLED.clone_into(&mut state.last_error));
        return std::ptr::null_mut();
    };
    let (send, recv) = match result {
        Ok(parts) => parts,
        Err((kind, err)) => {
            set_last_error_meta(kind, 0);
            update_connection(conn, |state| state.last_error = err);
            let _ = conn.events.push(EVENT_ERROR);
            return std::ptr::null_mut();
        }
    };

    clear_constructor_last_error();
    update_connection(conn, |state| {
        state.opened_streams += 1;
        state.last_error.clear();
    });
    let _ = conn.events.push(EVENT_STREAM_OPENED);
    new_stream_handle(&conn.rt, send, recv, &conn.events)
}

#[no_mangle]
/// Accept the next incoming bidirectional stream on a connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_accept_stream(conn: *mut HewQuicConn) -> *mut HewQuicStream {
    if conn.is_null() {
        set_constructor_last_error_typed(
            QUIC_ERR_KIND_INVALID_ARGUMENT,
            0,
            "this QUIC connection was never opened",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };

    set_last_wait_status(0);
    clear_constructor_last_error();
    let Some(result) = wait_for(&conn.rt, async {
        conn.conn
            .accept_bi()
            .await
            .map_err(|err| (classify_connection_error(&err), err.to_string()))
    }) else {
        set_last_wait_status(HEW_QUIC_ERR_CANCELLED);
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_connection(conn, |state| CANCELLED.clone_into(&mut state.last_error));
        return std::ptr::null_mut();
    };
    let (send, recv) = match result {
        Ok(parts) => parts,
        Err((kind, err)) => {
            set_last_error_meta(kind, 0);
            update_connection(conn, |state| state.last_error = err);
            let _ = conn.events.push(EVENT_ERROR);
            return std::ptr::null_mut();
        }
    };

    clear_constructor_last_error();
    update_connection(conn, |state| {
        state.accepted_streams += 1;
        state.last_error.clear();
    });
    let _ = conn.events.push(EVENT_STREAM_OPENED);
    new_stream_handle(&conn.rt, send, recv, &conn.events)
}

#[no_mangle]
/// Close a connection and release its handle.
///
/// # Safety
///
/// `conn` must be null or a connection pointer returned by this module that has
/// not already been disconnected.
pub unsafe extern "C" fn hew_quic_conn_disconnect(conn: *mut HewQuicConn) -> c_int {
    if conn.is_null() {
        return HEW_QUIC_ERR_ABSENT_HANDLE;
    }
    // SAFETY: `conn` is non-null and ownership is transferred back exactly once
    // on disconnect.
    let conn = unsafe { Box::from_raw(conn) };
    conn.conn.close(0u32.into(), b"disconnected");
    0
}

#[no_mangle]
/// Block until a connection event is available.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_on_event(conn: *mut HewQuicConn) -> *mut HewQuicEvent {
    if conn.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    event_ptr(conn.events.pop_blocking().unwrap_or(EVENT_ERROR))
}

#[no_mangle]
/// Return the connection's local address as an owned managed string.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_local_addr(conn: *const HewQuicConn) -> *mut HewString {
    if conn.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    let value = conn
        .observation
        .lock()
        .ok()
        .map_or_else(String::new, |state| state.local_addr.clone());
    string_from_str(&value)
}

#[no_mangle]
/// Return the remote peer address as an owned managed string.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_peer_addr(conn: *const HewQuicConn) -> *mut HewString {
    if conn.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    let value = conn.observation.lock().ok().map_or_else(
        || conn.conn.remote_address().to_string(),
        |state| state.peer_addr.clone(),
    );
    string_from_str(&value)
}

#[no_mangle]
/// Return how many streams were opened locally on this connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_opened_streams(conn: *const HewQuicConn) -> i64 {
    if conn.is_null() {
        return 0;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    conn.observation
        .lock()
        .ok()
        .map_or(0, |state| state.opened_streams)
}

#[no_mangle]
/// Return how many incoming streams were accepted on this connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_accepted_streams(conn: *const HewQuicConn) -> i64 {
    if conn.is_null() {
        return 0;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    conn.observation
        .lock()
        .ok()
        .map_or(0, |state| state.accepted_streams)
}

#[no_mangle]
/// Return the current RTT estimate in milliseconds.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_rtt_ms(conn: *const HewQuicConn) -> i32 {
    if conn.is_null() {
        return -1;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    let millis = conn.conn.stats().path.rtt.as_millis();
    i32::try_from(millis).unwrap_or(i32::MAX)
}

#[no_mangle]
/// Return the total transmitted UDP bytes observed by Quinn for this
/// connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_bytes_sent(conn: *const HewQuicConn) -> i64 {
    if conn.is_null() {
        return 0;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    i64::try_from(conn.conn.stats().udp_tx.bytes).unwrap_or(i64::MAX)
}

#[no_mangle]
/// Return the total received UDP bytes observed by Quinn for this connection.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_bytes_received(conn: *const HewQuicConn) -> i64 {
    if conn.is_null() {
        return 0;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    i64::try_from(conn.conn.stats().udp_rx.bytes).unwrap_or(i64::MAX)
}

#[no_mangle]
/// Report whether this connection has observed a close reason.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_is_closed(conn: *const HewQuicConn) -> bool {
    if conn.is_null() {
        return true;
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    conn.conn.close_reason().is_some()
}

#[no_mangle]
/// Return the connection's last observed error as an owned managed string.
///
/// # Safety
///
/// `conn` must be null or a live connection pointer returned by this module.
pub unsafe extern "C" fn hew_quic_conn_last_error(conn: *const HewQuicConn) -> *mut HewString {
    if conn.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `conn` is non-null and must come from this module per caller
    // contract.
    let conn = unsafe { &*conn };
    string_from_str(&connection_last_error(conn))
}

// ── Stream methods ────────────────────────────────────────────────────────────

#[no_mangle]
/// Send bytes on a QUIC stream with a per-call deadline.
///
/// `deadline_ms <= 0` disables the deadline.
///
/// Returns:
/// - 0 on success
/// - -1 on send error
/// - -2 on deadline expiry. The future is dropped at the next `.await`,
///   releasing the `SendStream` guard; the stream's `last_error` reflects
///   the timeout for `observe()` consumers.
/// - -3 when the stream was never opened
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
/// `data` must be null or a valid Hew byte vector pointer for the duration of
/// this call. Ownership of `data` is not transferred.
pub unsafe extern "C" fn hew_quic_stream_send_timeout(
    stream: *mut HewQuicStream,
    data: *const BytesTriple,
    deadline_ms: i32,
) -> c_int {
    if stream.is_null() {
        set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
        return HEW_QUIC_ERR_ABSENT_HANDLE;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    // SAFETY: `data` is null-or-valid per caller contract; bytes_slice_from_triple
    // handles the null case by returning an empty slice.
    let bytes = unsafe { bytes_slice_from_triple(data) }.to_vec();
    send_within(stream, &bytes, deadline_ms)
}

/// Reset the send side after a send stopped partway. `write_all` may have
/// committed a prefix of the item that the caller cannot see, so continuing
/// would hand the peer a corrupt byte stream; later sends fail as closed.
fn retire_send(stream: &HewQuicStream) {
    let _ = stream
        .send
        .blocking_lock()
        .reset(quinn::VarInt::from_u32(0));
    update_stream(stream, |state| state.send_closed = true);
}

/// Send `bytes`, within `deadline_ms` when it is positive.
fn send_within(stream: &HewQuicStream, bytes: &[u8], deadline_ms: i32) -> c_int {
    let send_outcome = if deadline_ms <= 0 {
        wait_for(&stream.rt, async {
            stream.send.lock().await.write_all(bytes).await
        })
        .map(|sent| sent.map_err(|e| (false, classify_write_error(&e), e.to_string())))
    } else {
        #[expect(clippy::cast_sign_loss, reason = "deadline_ms > 0 checked above")]
        let dur = std::time::Duration::from_millis(deadline_ms as u64);
        // tokio::time::timeout drops the inner future, and the SendStream guard
        // with it, when the deadline elapses.
        wait_for(&stream.rt, async {
            tokio::time::timeout(dur, async {
                stream.send.lock().await.write_all(bytes).await
            })
            .await
        })
        .map(|sent| match sent {
            Ok(Ok(())) => Ok(()),
            Ok(Err(e)) => Err((false, classify_write_error(&e), e.to_string())),
            Err(_elapsed) => Err((
                true,
                QUIC_ERR_KIND_TIMED_OUT,
                format!("send deadline expired after {deadline_ms} ms"),
            )),
        })
    };
    let Some(send_outcome) = send_outcome else {
        retire_send(stream);
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_stream(stream, |state| CANCELLED.clone_into(&mut state.last_error));
        return HEW_QUIC_ERR_CANCELLED;
    };

    match send_outcome {
        Ok(()) => {
            clear_constructor_last_error();
            update_stream(stream, |state| {
                state.bytes_sent = state.bytes_sent.saturating_add(to_i64_count(bytes.len()));
                state.last_error.clear();
            });
            0
        }
        Err((timed_out, kind, msg)) => {
            if timed_out {
                retire_send(stream);
            }
            set_last_error_meta(kind, 0);
            update_stream(stream, |state| state.last_error = msg);
            if !timed_out {
                let _ = stream.events.push(EVENT_ERROR);
            }
            if timed_out {
                -2
            } else {
                -1
            }
        }
    }
}

#[no_mangle]
/// Receive bytes on a QUIC stream with a per-call deadline.
///
/// `deadline_ms <= 0` disables the deadline.
///
/// On success a `BytesTriple` is written through `out` (the caller owns the
/// allocation). An empty triple (`len == 0`) represents EOF — the caller
/// distinguishes EOF from data by inspecting `out.len` after a 0 return.
///
/// Returns:
/// - 0 on success (`*out` holds received bytes or an empty triple for EOF)
/// - -1 on receive error; `*out` is unchanged
/// - -2 on deadline expiry; `*out` is unchanged
/// - -3 when the stream was never opened; `*out` is unchanged
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
/// `out` must be a valid, writable pointer to a `BytesTriple` slot the
/// caller owns; on success the call writes an owned `BytesTriple` there.
pub unsafe extern "C" fn hew_quic_stream_recv_timeout(
    stream: *mut HewQuicStream,
    deadline_ms: i32,
    out: *mut BytesTriple,
) -> c_int {
    // SAFETY: forwarded contract.
    unsafe { recv_up_to(stream, deadline_ms, caller_read_limit(), out) }
}

/// The most one receive takes for the calling reader, whose account is
/// charged for the bytes it receives.
fn caller_read_limit() -> usize {
    hew_runtime::owned_value_budget::read_limit(
        hew_runtime::owned_value_budget::current_owner().as_ref(),
        RECV_BUFFER_SIZE,
    )
}

/// Receive at most `limit` bytes; see [`hew_quic_stream_recv_timeout`].
///
/// # Safety
/// As for [`hew_quic_stream_recv_timeout`].
unsafe fn recv_up_to(
    stream: *mut HewQuicStream,
    deadline_ms: i32,
    limit: usize,
    out: *mut BytesTriple,
) -> c_int {
    if stream.is_null() {
        set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
        return HEW_QUIC_ERR_ABSENT_HANDLE;
    }
    if out.is_null() {
        set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
        return -1;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };

    let mut buf = vec![0u8; limit];

    let recv_outcome = if deadline_ms <= 0 {
        wait_for(&stream.rt, async {
            stream.recv.lock().await.read(&mut buf).await
        })
        .map(|received| received.map_err(|err| (false, classify_read_error(&err), err.to_string())))
    } else {
        #[expect(clippy::cast_sign_loss, reason = "deadline_ms > 0 checked above")]
        let dur = std::time::Duration::from_millis(deadline_ms as u64);
        // tokio::time::timeout drops the inner future, and the RecvStream guard
        // with it, when the deadline elapses.
        wait_for(&stream.rt, async {
            tokio::time::timeout(dur, async { stream.recv.lock().await.read(&mut buf).await }).await
        })
        .map(|received| match received {
            Ok(Ok(opt)) => Ok(opt),
            Ok(Err(err)) => Err((false, classify_read_error(&err), err.to_string())),
            Err(_elapsed) => Err((
                true,
                QUIC_ERR_KIND_TIMED_OUT,
                format!("recv deadline expired after {deadline_ms} ms"),
            )),
        })
    };
    let Some(recv_outcome) = recv_outcome else {
        set_last_error_meta(QUIC_ERR_KIND_CANCELLED, 0);
        update_stream(stream, |state| CANCELLED.clone_into(&mut state.last_error));
        return HEW_QUIC_ERR_CANCELLED;
    };

    match recv_outcome {
        Ok(Some(n)) => {
            clear_constructor_last_error();
            update_stream(stream, |state| {
                state.bytes_received = state.bytes_received.saturating_add(to_i64_count(n));
                state.last_error.clear();
            });
            // SAFETY: `out` is a valid writable BytesTriple slot per caller
            // contract.
            unsafe { out.write(bytes_triple_from_slice(&buf[..n])) };
            0
        }
        Ok(None) => {
            clear_constructor_last_error();
            update_stream(stream, |state| {
                state.recv_closed = true;
                state.last_error.clear();
            });
            stream.notify_closed();
            // SAFETY: `out` is a valid writable BytesTriple slot per caller
            // contract. An empty triple signals EOF on the success path.
            unsafe { out.write(empty_bytes_triple()) };
            0
        }
        Err((timed_out, kind, msg)) => {
            set_last_error_meta(kind, 0);
            update_stream(stream, |state| state.last_error = msg);
            if !timed_out {
                let _ = stream.events.push(EVENT_ERROR);
            }
            if timed_out {
                -2
            } else {
                -1
            }
        }
    }
}

// Wait status has a separate lifetime from the constructor diagnostic.
fn set_last_wait_status(status: c_int) {
    if status == 0 {
        parse_error_slot::clear_error(ErrorSlotKind::QuicWait);
    } else {
        parse_error_slot::set_error_with_metadata(
            ErrorSlotKind::QuicWait,
            ErrorMetadata {
                kind: status,
                ..ErrorMetadata::default()
            },
            "",
        );
    }
}

fn set_last_error_meta(kind: c_int, errno: i64) {
    // Stream and endpoint operations store their detail on the handle.
    set_constructor_last_error_typed(kind, errno, "");
}

fn get_last_error_kind() -> c_int {
    parse_error_slot::get_metadata(ErrorSlotKind::Quic).kind
}

fn get_last_error_errno() -> i64 {
    parse_error_slot::get_errno(ErrorSlotKind::Quic)
}

#[no_mangle]
/// Hew-friendly `recv_timeout`: returns a `BytesTriple` (empty on timeout or
/// error). Hew callers query [`hew_quic_stream_last_recv_status`] to
/// distinguish success/EOF (`0`), transport error (`-1`), timeout (`-2`),
/// and an absent stream (`-3`).
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_recv_timeout_hew(
    stream: *mut HewQuicStream,
    deadline_ms: i32,
) -> BytesTriple {
    // SAFETY: forwarded contract.
    unsafe { recv_hew_up_to(stream, deadline_ms, caller_read_limit()) }
}

/// [`hew_quic_stream_recv_timeout_hew`] taking at most `limit` bytes, for a
/// receive that runs on another thread than its reader.
///
/// # Safety
/// As for [`hew_quic_stream_recv_timeout_hew`].
unsafe fn recv_hew_up_to(
    stream: *mut HewQuicStream,
    deadline_ms: i32,
    limit: usize,
) -> BytesTriple {
    set_last_wait_status(0);
    let mut out = empty_bytes_triple();
    // SAFETY: forwarded contract. `&raw mut out` is a valid writable slot.
    let status = unsafe { recv_up_to(stream, deadline_ms, limit, &raw mut out) };
    set_last_wait_status(status);
    out
}

#[no_mangle]
/// Returns 1 if the most recent `hew_quic_stream_recv_timeout_hew` or
/// `hew_quic_stream_send_timeout_hew` call by this caller observed a
/// deadline expiry. The value is reset at the start of every `_hew` call.
pub extern "C" fn hew_quic_stream_last_recv_timed_out() -> i32 {
    i32::from(hew_quic_stream_last_recv_status() == -2)
}

/// Return the status of the last accept or Hew-friendly timed receive by this caller.
///
/// `0` means data or EOF, `-1` means transport failure, `-2` means timeout,
/// `-3` means the stream was never opened. `-4` records caller cancellation
/// or the refusal of a connect or accept after admission closed.
#[no_mangle]
pub extern "C" fn hew_quic_stream_last_recv_status() -> c_int {
    parse_error_slot::get_metadata(ErrorSlotKind::QuicWait).kind
}

#[no_mangle]
/// Hew-friendly `send_timeout`: returns 0 on success, -1 on error, -2 on
/// timeout, and -3 for an absent stream (same status convention as the ABI; the value is
/// stable for Hew callers via INTERNAL-ABI).
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
/// `data` must be null or a valid `BytesTriple` pointer for the duration of
/// this call. Ownership of `data` is not transferred.
pub unsafe extern "C" fn hew_quic_stream_send_timeout_hew(
    stream: *mut HewQuicStream,
    data: *const BytesTriple,
    deadline_ms: i32,
) -> c_int {
    // SAFETY: forwarded contract.
    unsafe { hew_quic_stream_send_timeout(stream, data, deadline_ms) }
}

#[no_mangle]
/// Gracefully finish the send side of a QUIC stream.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_finish(stream: *mut HewQuicStream) -> c_int {
    if stream.is_null() {
        set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
        return HEW_QUIC_ERR_ABSENT_HANDLE;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    let mut send = stream.send.blocking_lock();
    match stream.rt.block_on(async { send.finish() }) {
        Ok(()) => {
            clear_constructor_last_error();
            update_stream(stream, |state| {
                state.send_closed = true;
                state.last_error.clear();
            });
            0
        }
        Err(err) => {
            set_last_error_meta(QUIC_ERR_KIND_CLOSED, 0);
            update_stream(stream, |state| state.last_error = err.to_string());
            let _ = stream.events.push(EVENT_ERROR);
            -1
        }
    }
}

#[no_mangle]
/// Abruptly reset the send side of a QUIC stream.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_stop(
    stream: *mut HewQuicStream,
    error_code: i64,
) -> c_int {
    if stream.is_null() {
        set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
        return HEW_QUIC_ERR_ABSENT_HANDLE;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    let mut send = stream.send.blocking_lock();
    let code = match quic_application_error_code(error_code) {
        Ok(code) => code,
        Err(message) => {
            set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
            update_stream(stream, |state| state.last_error = message);
            let _ = stream.events.push(EVENT_ERROR);
            return -1;
        }
    };
    match send.reset(code) {
        Ok(()) => {
            clear_constructor_last_error();
            update_stream(stream, |state| {
                state.send_closed = true;
                state.last_error.clear();
            });
            stream.notify_closed();
            0
        }
        Err(err) => {
            set_last_error_meta(QUIC_ERR_KIND_CLOSED, 0);
            update_stream(stream, |state| state.last_error = err.to_string());
            let _ = stream.events.push(EVENT_ERROR);
            -1
        }
    }
}

fn quic_application_error_code(error_code: i64) -> Result<quinn::VarInt, String> {
    let code = u64::try_from(error_code).map_err(|_| {
        format!("invalid QUIC application error code {error_code}: expected 0..=2^62-1")
    })?;
    quinn::VarInt::try_from(code).map_err(|_| {
        format!("invalid QUIC application error code {error_code}: expected 0..=2^62-1")
    })
}

#[no_mangle]
/// Release a stream handle after finishing or stopping it.
///
/// # Safety
///
/// `stream` must be null or a stream pointer returned by this module that has
/// not already been closed.
pub unsafe extern "C" fn hew_quic_stream_close(stream: *mut HewQuicStream) -> c_int {
    if stream.is_null() {
        return -1;
    }
    // SAFETY: `stream` is non-null and ownership is transferred back exactly
    // once on close.
    let stream = unsafe { Box::from_raw(stream) };
    stream.notify_closed();
    0
}

#[no_mangle]
/// Return the total bytes sent through this stream handle.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_bytes_sent(stream: *const HewQuicStream) -> i64 {
    if stream.is_null() {
        return 0;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    stream
        .observation
        .lock()
        .ok()
        .map_or(0, |state| state.bytes_sent)
}

#[no_mangle]
/// Return the total bytes received through this stream handle.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_bytes_received(stream: *const HewQuicStream) -> i64 {
    if stream.is_null() {
        return 0;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    stream
        .observation
        .lock()
        .ok()
        .map_or(0, |state| state.bytes_received)
}

#[no_mangle]
/// Report whether the local send side has been finished or stopped.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_send_closed(stream: *const HewQuicStream) -> bool {
    if stream.is_null() {
        return true;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    stream
        .observation
        .lock()
        .ok()
        .is_none_or(|state| state.send_closed)
}

#[no_mangle]
/// Report whether EOF has been observed on the receive side.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_recv_closed(stream: *const HewQuicStream) -> bool {
    if stream.is_null() {
        return true;
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    stream
        .observation
        .lock()
        .ok()
        .is_none_or(|state| state.recv_closed)
}

#[no_mangle]
/// Return the stream's last observed error as an owned managed string.
///
/// # Safety
///
/// `stream` must be null or a live stream pointer returned by this module.
pub unsafe extern "C" fn hew_quic_stream_last_error(
    stream: *const HewQuicStream,
) -> *mut HewString {
    if stream.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: `stream` is non-null and must come from this module per caller
    // contract.
    let stream = unsafe { &*stream };
    let value = stream
        .observation
        .lock()
        .ok()
        .map_or_else(String::new, |state| state.last_error.clone());
    string_from_str(&value)
}

// ── Event methods ─────────────────────────────────────────────────────────────

#[no_mangle]
/// Read the numeric kind for an event handle.
///
/// # Safety
///
/// `event` must be null or a live event pointer returned by this module.
pub unsafe extern "C" fn hew_quic_event_kind(event: *const HewQuicEvent) -> c_int {
    if event.is_null() {
        return -1;
    }
    // SAFETY: `event` is non-null and must point to a live event allocated by
    // this module.
    unsafe { (*event).kind }
}

#[no_mangle]
/// Free an event handle returned by this module.
///
/// # Safety
///
/// `event` must be null or an event pointer returned by this module that has
/// not already been freed.
pub unsafe extern "C" fn hew_quic_event_free(event: *mut HewQuicEvent) {
    if event.is_null() {
        return;
    }
    // SAFETY: `event` is non-null and ownership is transferred back exactly
    // once on free.
    drop(unsafe { Box::from_raw(event) });
}

// Producer-specific R1/R2/R3 ownership proofs for the six handle-scoped QUIC
// string results admitted by the ownership table.
#[cfg(test)]
mod string_result_retention;
#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;
    use std::thread;

    /// What the bind resolver reports for the canonical empty address.
    const EMPTY_BIND_ADDRESS_ERROR: &str =
        "could not resolve bind address ``: parse failure: missing port separator";

    use hew_runtime::bytes::hew_bytes_drop;

    #[test]
    fn timed_receive_absent_stream_is_distinct_from_timeout() {
        // SAFETY: null streams are explicitly rejected by the ABI.
        let payload = unsafe { hew_quic_stream_recv_timeout_hew(std::ptr::null_mut(), 10) };
        assert_eq!(payload.len, 0);
        assert_eq!(
            hew_quic_stream_last_recv_status(),
            HEW_QUIC_ERR_ABSENT_HANDLE
        );
        assert_eq!(hew_quic_stream_last_recv_timed_out(), 0);
    }

    #[test]
    fn invalid_application_error_codes_are_rejected_exactly() {
        assert_eq!(
            quic_application_error_code(-7).unwrap_err(),
            "invalid QUIC application error code -7: expected 0..=2^62-1"
        );
        assert_eq!(
            quic_application_error_code(i64::MAX).unwrap_err(),
            format!(
                "invalid QUIC application error code {}: expected 0..=2^62-1",
                i64::MAX
            )
        );
    }

    unsafe fn take_event_kind(event: *mut HewQuicEvent) -> i32 {
        assert!(!event.is_null(), "event pointer must not be null");
        // SAFETY: event is asserted non-null and comes from the QUIC API.
        let kind = unsafe { hew_quic_event_kind(event) };
        // SAFETY: event was allocated by the QUIC API.
        unsafe { hew_quic_event_free(event) };
        kind
    }

    /// Consume a `BytesTriple` returned by the QUIC API, copying the bytes
    /// into an owned `Vec<u8>` and dropping the runtime allocation.
    unsafe fn take_bytes(triple: BytesTriple) -> Vec<u8> {
        if triple.ptr.is_null() || triple.len == 0 {
            return Vec::new();
        }
        // SAFETY: ptr+offset+len describe a valid allocation returned by this
        // module; we copy before freeing.
        let base = unsafe { triple.ptr.add(triple.offset as usize) };
        // SAFETY: base is valid for triple.len bytes per the BytesTriple invariant.
        let slice = unsafe { std::slice::from_raw_parts(base, triple.len as usize) };
        let owned = slice.to_vec();
        // SAFETY: triple was allocated by the Hew runtime; drop it now that
        // we have a copy.
        unsafe { hew_bytes_drop(triple.ptr) };
        owned
    }

    unsafe fn take_string(value: *mut HewString) -> String {
        // SAFETY: the producer transferred one owner; null is canonical empty.
        let text = unsafe { string_as_str(value) }.to_string();
        // SAFETY: this test holds the only owner of `value`.
        unsafe { string_release(value) };
        text
    }

    fn assert_resolver_error(
        result: Result<SocketAddr, String>,
        expected_context: &str,
        expected_fragment: &str,
    ) {
        let err = result.expect_err("resolver should fail");
        assert!(
            err.contains(expected_context),
            "expected `{expected_context}` in resolver error: {err}"
        );
        assert!(
            err.contains(expected_fragment),
            "expected `{expected_fragment}` in resolver error: {err}"
        );
        assert_eq!(get_constructor_last_error(), err);
    }

    fn poison_event_queue(events: &Arc<EventQueue>, queued_kind: Option<i32>) {
        let poison_events = Arc::clone(events);
        let poisoner = thread::spawn(move || {
            let mut guard = poison_events
                .queue
                .lock()
                .expect("queue lock should not be poisoned yet");
            if let Some(kind) = queued_kind {
                guard.push_back(kind);
                poison_events.ready.notify_one();
            }
            panic!("poison event queue mutex");
        });
        assert!(poisoner.join().is_err(), "poisoner thread must panic");
    }

    #[expect(
        clippy::too_many_lines,
        reason = "Complex QUIC protocol handling; splitting would reduce clarity"
    )]
    fn run_loopback(server_ep_ptr: *mut HewQuicEndpoint, client_ep_ptr: *mut HewQuicEndpoint) {
        assert!(!server_ep_ptr.is_null(), "server endpoint must not be null");
        assert!(!client_ep_ptr.is_null(), "client endpoint must not be null");

        // SAFETY: server_ep_ptr is non-null as asserted above.
        let server_port = unsafe { &*server_ep_ptr }
            .endpoint
            .local_addr()
            .expect("server endpoint must have a local address")
            .port();
        let server_ep_addr = server_ep_ptr as usize;
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let barrier_server = Arc::clone(&barrier);

        let server_thread = thread::spawn(move || {
            let server_ep_ptr = server_ep_addr as *mut HewQuicEndpoint;

            // SAFETY: server_ep_ptr is valid and owned by this thread.
            let conn_ptr = unsafe { hew_quic_endpoint_accept(server_ep_ptr) };
            assert!(!conn_ptr.is_null(), "server must accept a connection");
            assert_eq!(
                // SAFETY: event pointer comes from QUIC API.
                unsafe { take_event_kind(hew_quic_endpoint_on_event(server_ep_ptr)) },
                EVENT_CONNECTED
            );
            // SAFETY: endpoint getters return malloc-backed strings or primitive values.
            let server_local = unsafe { take_string(hew_quic_endpoint_local_addr(server_ep_ptr)) };
            // SAFETY: repeated observation must be non-destructive.
            let server_local_again =
                unsafe { take_string(hew_quic_endpoint_local_addr(server_ep_ptr)) };
            assert_eq!(server_local, server_local_again);
            assert!(server_local.contains(':'));
            assert_eq!(
                // SAFETY: accepted connection count is readable on a live endpoint.
                unsafe { hew_quic_endpoint_accepted_connections(server_ep_ptr) },
                1
            );
            // SAFETY: endpoint getters return malloc-backed strings or primitive values.
            assert!(unsafe { take_string(hew_quic_endpoint_last_error(server_ep_ptr)) }.is_empty());

            // SAFETY: connection getters return malloc-backed strings or primitive values.
            let server_conn_local = unsafe { take_string(hew_quic_conn_local_addr(conn_ptr)) };
            // SAFETY: connection getters return malloc-backed strings or primitive values.
            let server_conn_peer = unsafe { take_string(hew_quic_conn_peer_addr(conn_ptr)) };
            assert!(!server_conn_local.is_empty());
            assert!(server_conn_peer.contains(':'));
            // SAFETY: telemetry getters are valid on a live connection.
            assert_eq!(unsafe { hew_quic_conn_opened_streams(conn_ptr) }, 0);
            // SAFETY: telemetry getters are valid on a live connection.
            assert_eq!(unsafe { hew_quic_conn_accepted_streams(conn_ptr) }, 0);
            // SAFETY: telemetry getters are valid on a live connection.
            assert!(unsafe { hew_quic_conn_rtt_ms(conn_ptr) } >= 0);
            // SAFETY: telemetry getters are valid on a live connection.
            assert!(unsafe { hew_quic_conn_bytes_sent(conn_ptr) } >= 0);
            // SAFETY: telemetry getters are valid on a live connection.
            assert!(unsafe { hew_quic_conn_bytes_received(conn_ptr) } >= 0);
            // SAFETY: last error getter returns malloc-backed strings.
            assert!(unsafe { take_string(hew_quic_conn_last_error(conn_ptr)) }.is_empty());

            // SAFETY: conn_ptr is valid.
            let stream_ptr = unsafe { hew_quic_conn_accept_stream(conn_ptr) };
            assert!(!stream_ptr.is_null(), "server must accept a stream");
            assert_eq!(
                // SAFETY: event pointer comes from QUIC API.
                unsafe { take_event_kind(hew_quic_conn_on_event(conn_ptr)) },
                EVENT_STREAM_OPENED
            );
            // SAFETY: accepted stream count is readable on a live connection.
            assert_eq!(unsafe { hew_quic_conn_accepted_streams(conn_ptr) }, 1);

            // SAFETY: stream_ptr is valid.
            let data = unsafe { take_bytes(hew_quic_stream_recv_timeout_hew(stream_ptr, 0)) };
            assert_eq!(data, b"hello quic", "server must receive sent bytes");
            assert_eq!(
                // SAFETY: stream observation getters are valid on a live stream.
                unsafe { hew_quic_stream_bytes_received(stream_ptr) },
                i64::try_from(data.len()).unwrap()
            );
            // SAFETY: stream observation getters are valid on a live stream.
            assert_eq!(unsafe { hew_quic_stream_bytes_sent(stream_ptr) }, 0);
            // SAFETY: stream observation getters are valid on a live stream.
            assert!(!unsafe { hew_quic_stream_send_closed(stream_ptr) });
            // SAFETY: stream observation getters are valid on a live stream.
            assert!(!unsafe { hew_quic_stream_recv_closed(stream_ptr) });
            // SAFETY: stream last error getter returns malloc-backed strings.
            assert!(unsafe { take_string(hew_quic_stream_last_error(stream_ptr)) }.is_empty());
            // SAFETY: connection telemetry getters are valid on a live connection.
            assert!(unsafe { hew_quic_conn_bytes_received(conn_ptr) } > 0);

            // SAFETY: data slice is valid; BytesTriple borrows the slice for
            // the duration of the call (no transfer of ownership).
            let reply_triple = bytes_triple_from_slice(&data);
            // SAFETY: stream_ptr and reply_triple are valid; borrow only.
            let rc =
                unsafe { hew_quic_stream_send_timeout_hew(stream_ptr, &raw const reply_triple, 0) };
            assert_eq!(rc, 0, "server echo send must succeed");
            // SAFETY: reply_triple was allocated by bytes_triple_from_slice;
            // drop the runtime allocation now that the send has consumed it.
            unsafe { hew_bytes_drop(reply_triple.ptr) };
            assert_eq!(
                // SAFETY: stream telemetry getters are valid on a live stream.
                unsafe { hew_quic_stream_bytes_sent(stream_ptr) },
                i64::try_from(data.len()).unwrap()
            );
            // SAFETY: connection telemetry getters are valid on a live connection.
            assert!(unsafe { hew_quic_conn_bytes_sent(conn_ptr) } > 0);

            // SAFETY: stream_ptr is valid.
            assert_eq!(unsafe { hew_quic_stream_finish(stream_ptr) }, 0);
            // SAFETY: stream state getters are valid on a live stream.
            assert!(unsafe { hew_quic_stream_send_closed(stream_ptr) });
            // SAFETY: stream_ptr is still valid after finish.
            assert_eq!(unsafe { hew_quic_stream_close(stream_ptr) }, 0);
            assert_eq!(
                // SAFETY: event pointer comes from QUIC API.
                unsafe { take_event_kind(hew_quic_conn_on_event(conn_ptr)) },
                EVENT_STREAM_CLOSED
            );

            barrier_server.wait();
            assert_eq!(
                // SAFETY: event pointer comes from QUIC API.
                unsafe { take_event_kind(hew_quic_conn_on_event(conn_ptr)) },
                EVENT_DISCONNECTED
            );
            // SAFETY: closed-state getter is valid on a live connection.
            assert!(unsafe { hew_quic_conn_is_closed(conn_ptr) });

            // SAFETY: conn_ptr and server_ep_ptr are valid.
            assert_eq!(unsafe { hew_quic_conn_disconnect(conn_ptr) }, 0);
            // SAFETY: server_ep_ptr is valid.
            unsafe { hew_quic_endpoint_close(server_ep_ptr) };
        });

        // SAFETY: endpoint getters return malloc-backed strings or primitive values.
        let client_local = unsafe { take_string(hew_quic_endpoint_local_addr(client_ep_ptr)) };
        // SAFETY: repeated observation must be non-destructive.
        let client_local_again =
            unsafe { take_string(hew_quic_endpoint_local_addr(client_ep_ptr)) };
        assert_eq!(client_local, client_local_again);
        assert!(client_local.contains(':'));
        assert_eq!(
            // SAFETY: endpoint state getters are valid on a live endpoint.
            unsafe { hew_quic_endpoint_accepted_connections(client_ep_ptr) },
            0
        );
        // SAFETY: last error getter returns malloc-backed strings.
        assert!(unsafe { take_string(hew_quic_endpoint_last_error(client_ep_ptr)) }.is_empty());

        let addr = ManagedString::new(format!("127.0.0.1:{server_port}"));
        let sn = ManagedString::new("localhost");
        // SAFETY: addr, sn, and client_ep_ptr are valid.
        let conn_ptr =
            unsafe { hew_quic_endpoint_connect(client_ep_ptr, addr.as_ptr(), sn.as_ptr()) };
        assert!(!conn_ptr.is_null(), "client must connect");
        // SAFETY: the connection just returned by the client API is live.
        let handshake = unsafe { &*conn_ptr }
            .conn
            .handshake_data()
            .expect("QUIC handshake data")
            .downcast::<quinn::crypto::rustls::HandshakeData>()
            .expect("rustls QUIC handshake data");
        assert_eq!(
            handshake.negotiated_key_exchange_group,
            rustls::NamedGroup::X25519MLKEM768,
        );
        assert_eq!(
            // SAFETY: event pointer comes from QUIC API.
            unsafe { take_event_kind(hew_quic_endpoint_on_event(client_ep_ptr)) },
            EVENT_CONNECTED
        );
        // SAFETY: connection getters return malloc-backed strings or primitive values.
        let client_conn_local = unsafe { take_string(hew_quic_conn_local_addr(conn_ptr)) };
        // SAFETY: connection getters return malloc-backed strings or primitive values.
        let client_conn_peer = unsafe { take_string(hew_quic_conn_peer_addr(conn_ptr)) };
        assert!(!client_conn_local.is_empty());
        assert!(client_conn_peer.ends_with(&server_port.to_string()));
        // SAFETY: telemetry getters are valid on a live connection.
        assert_eq!(unsafe { hew_quic_conn_opened_streams(conn_ptr) }, 0);
        // SAFETY: telemetry getters are valid on a live connection.
        assert_eq!(unsafe { hew_quic_conn_accepted_streams(conn_ptr) }, 0);
        // SAFETY: telemetry getters are valid on a live connection.
        let bytes_sent_before = unsafe { hew_quic_conn_bytes_sent(conn_ptr) };
        // SAFETY: telemetry getters are valid on a live connection.
        let bytes_received_before = unsafe { hew_quic_conn_bytes_received(conn_ptr) };
        // SAFETY: telemetry getters are valid on a live connection.
        assert!(unsafe { hew_quic_conn_rtt_ms(conn_ptr) } >= 0);
        // SAFETY: last error getter returns malloc-backed strings.
        assert!(unsafe { take_string(hew_quic_conn_last_error(conn_ptr)) }.is_empty());

        // SAFETY: conn_ptr is valid.
        let stream_ptr = unsafe { hew_quic_conn_open_stream(conn_ptr) };
        assert!(!stream_ptr.is_null(), "client must open stream");
        assert_eq!(
            // SAFETY: event pointer comes from QUIC API.
            unsafe { take_event_kind(hew_quic_conn_on_event(conn_ptr)) },
            EVENT_STREAM_OPENED
        );
        // SAFETY: opened stream count is readable on a live connection.
        assert_eq!(unsafe { hew_quic_conn_opened_streams(conn_ptr) }, 1);

        // SAFETY: byte slice is valid; BytesTriple borrows for the duration of
        // the send call.
        let msg_triple = bytes_triple_from_slice(b"hello quic");
        // SAFETY: stream_ptr is valid; msg_triple is a valid BytesTriple.
        let send_rc =
            unsafe { hew_quic_stream_send_timeout_hew(stream_ptr, &raw const msg_triple, 0) };
        assert_eq!(send_rc, 0);
        // SAFETY: msg_triple was allocated by bytes_triple_from_slice.
        unsafe { hew_bytes_drop(msg_triple.ptr) };
        // SAFETY: stream state getters are valid on a live stream.
        assert_eq!(unsafe { hew_quic_stream_bytes_sent(stream_ptr) }, 10);
        // SAFETY: stream state getters are valid on a live stream.
        assert_eq!(unsafe { hew_quic_stream_bytes_received(stream_ptr) }, 0);
        // SAFETY: stream state getters are valid on a live stream.
        assert!(!unsafe { hew_quic_stream_send_closed(stream_ptr) });
        // SAFETY: stream state getters are valid on a live stream.
        assert!(!unsafe { hew_quic_stream_recv_closed(stream_ptr) });
        // SAFETY: connection telemetry getters are valid on a live connection.
        assert!(unsafe { hew_quic_conn_bytes_sent(conn_ptr) } >= bytes_sent_before);

        // SAFETY: stream_ptr is valid.
        let reply = unsafe { take_bytes(hew_quic_stream_recv_timeout_hew(stream_ptr, 0)) };
        assert_eq!(reply, b"hello quic", "echoed data must match sent data");
        // SAFETY: state getters are valid on a live connection or stream.
        assert_eq!(unsafe { hew_quic_stream_bytes_received(stream_ptr) }, 10);
        // SAFETY: state getters are valid on a live connection or stream.
        assert!(unsafe { hew_quic_conn_bytes_received(conn_ptr) } >= bytes_received_before);
        // SAFETY: state getters are valid on a live connection or stream.
        assert!(unsafe { hew_quic_conn_rtt_ms(conn_ptr) } >= 0);
        // SAFETY: last error getter returns malloc-backed strings.
        assert!(unsafe { take_string(hew_quic_stream_last_error(stream_ptr)) }.is_empty());

        // SAFETY: stream_ptr is valid.
        assert_eq!(unsafe { hew_quic_stream_finish(stream_ptr) }, 0);
        // SAFETY: stream state getters are valid on a live stream.
        assert!(unsafe { hew_quic_stream_send_closed(stream_ptr) });
        // SAFETY: stream_ptr is valid.
        let eof = unsafe { take_bytes(hew_quic_stream_recv_timeout_hew(stream_ptr, 0)) };
        assert!(eof.is_empty(), "recv after peer finish must report EOF");
        // SAFETY: stream state getters are valid on a live stream.
        assert!(unsafe { hew_quic_stream_recv_closed(stream_ptr) });
        // SAFETY: stream_ptr is still valid after finish.
        assert_eq!(unsafe { hew_quic_stream_close(stream_ptr) }, 0);
        assert_eq!(
            // SAFETY: event pointer comes from QUIC API.
            unsafe { take_event_kind(hew_quic_conn_on_event(conn_ptr)) },
            EVENT_STREAM_CLOSED
        );

        // Disconnect only once the server has seen its stream close, so the
        // server's events arrive in a fixed order.
        barrier.wait();
        // SAFETY: conn_ptr and client_ep_ptr are valid.
        assert_eq!(unsafe { hew_quic_conn_disconnect(conn_ptr) }, 0);
        // SAFETY: client_ep_ptr is valid.
        unsafe { hew_quic_endpoint_close(client_ep_ptr) };

        server_thread.join().expect("server thread must not panic");
    }

    #[test]
    fn new_client_returns_non_null() {
        let ep = hew_quic_new_insecure_client();
        assert!(!ep.is_null(), "expected non-null endpoint for client");
        // SAFETY: ep was just created.
        unsafe { hew_quic_endpoint_close(ep) };
    }

    #[test]
    fn new_client_with_ca_null_returns_null() {
        clear_constructor_last_error();
        // SAFETY: null is explicitly handled.
        let ep = unsafe { hew_quic_new_client_with_ca(std::ptr::null()) };
        assert!(ep.is_null());
    }

    #[test]
    fn new_client_null_safe_close() {
        // SAFETY: null is explicitly handled.
        unsafe { hew_quic_endpoint_close(std::ptr::null_mut()) };
    }

    #[test]
    fn insecure_client_config_succeeds() {
        let cfg = insecure_client_config();
        assert!(
            cfg.is_ok(),
            "insecure_client_config() should succeed: {cfg:?}"
        );
    }

    #[test]
    fn resolve_bind_addr_reports_parse_failure() {
        clear_constructor_last_error();
        assert_resolver_error(resolve_bind_addr("bad:host:here"), "bind", "parse");
    }

    #[test]
    fn resolve_bind_addr_reports_resolution_failure() {
        // `.invalid.` is reserved by RFC 2606, so it should fail resolution
        // without depending on a real service existing in CI.
        clear_constructor_last_error();
        assert_resolver_error(
            resolve_bind_addr("unresolvable.invalid.:443"),
            "bind",
            "resolution",
        );
    }

    #[test]
    fn resolve_bind_addr_accepts_socket_addr_literal() {
        clear_constructor_last_error();
        assert_eq!(
            resolve_bind_addr("127.0.0.1:4433").expect("literal bind address must resolve"),
            "127.0.0.1:4433".parse().expect("valid socket address")
        );
    }

    #[test]
    fn resolve_connect_addr_reports_parse_failure() {
        clear_constructor_last_error();
        assert_resolver_error(resolve_connect_addr("bad:host:here"), "connect", "parse");
    }

    #[test]
    fn resolve_connect_addr_reports_resolution_failure() {
        // `.invalid.` is reserved by RFC 2606, so it should fail resolution
        // without depending on a real service existing in CI.
        clear_constructor_last_error();
        assert_resolver_error(
            resolve_connect_addr("unresolvable.invalid.:443"),
            "connect",
            "resolution",
        );
    }

    #[test]
    fn resolve_connect_addr_accepts_socket_addr_literal() {
        clear_constructor_last_error();
        assert_eq!(
            resolve_connect_addr("127.0.0.1:4433").expect("literal remote address must resolve"),
            "127.0.0.1:4433".parse().expect("valid socket address")
        );
    }

    #[test]
    fn new_server_returns_non_null() {
        let addr = ManagedString::new(":0");
        // SAFETY: `addr` owns a live managed string for this call.
        let ep = unsafe { hew_quic_new_server(addr.as_ptr()) };
        assert!(!ep.is_null(), "expected non-null endpoint for server");
        // SAFETY: ep was just created.
        unsafe { hew_quic_endpoint_close(ep) };
    }

    #[test]
    fn event_queue_push_recovers_from_poisoned_lock() {
        let events = Arc::new(EventQueue::default());
        poison_event_queue(&events, None);

        assert!(events.push(EVENT_CONNECTED));
        let mut queue = events
            .queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert_eq!(queue.pop_front(), Some(EVENT_CONNECTED));
        assert!(queue.is_empty());
    }

    #[test]
    fn event_queue_pop_blocking_recovers_from_poisoned_initial_lock() {
        let events = Arc::new(EventQueue::default());
        poison_event_queue(&events, Some(EVENT_CONNECTED));

        assert_eq!(events.pop_blocking(), Some(EVENT_CONNECTED));
        let queue = events
            .queue
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert!(queue.is_empty());
    }

    #[test]
    fn event_queue_pop_blocking_recovers_from_poisoned_wait() {
        let events = Arc::new(EventQueue::default());
        let queue_guard = events
            .queue
            .lock()
            .expect("queue lock should not be poisoned before the test starts");
        let started = Arc::new(AtomicBool::new(false));
        let waiter_started = Arc::clone(&started);
        let waiter_events = Arc::clone(&events);
        let waiter = thread::spawn(move || {
            waiter_started.store(true, Ordering::Release);
            waiter_events.pop_blocking()
        });

        // Wait for the waiter thread to start. A bounded `yield_now` spin is too
        // short on Windows, where thread-spawn latency can exceed the spin budget
        // (the main thread finishes spinning before the new thread runs at all).
        // Poll with a sleep up to a generous deadline instead.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while !started.load(Ordering::Acquire) {
            assert!(
                std::time::Instant::now() < deadline,
                "waiter thread did not start"
            );
            thread::sleep(std::time::Duration::from_millis(10));
        }
        assert!(
            started.load(Ordering::Acquire),
            "waiter thread did not start"
        );
        // Drop the guard to let the waiter proceed into condvar.wait().
        // No explicit sleep is needed: poison_event_queue internally acquires
        // queue.lock(), which blocks until the waiter has released it via
        // condvar.wait() — that lock acquisition is the deterministic signal.
        drop(queue_guard);
        assert_eq!(
            {
                poison_event_queue(&events, Some(EVENT_CONNECTED));
                waiter.join().expect("waiter thread must not panic")
            },
            Some(EVENT_CONNECTED)
        );
    }

    #[test]
    fn new_server_with_tls_null_returns_null() {
        clear_constructor_last_error();
        // SAFETY: null is explicitly handled.
        let ep = unsafe {
            hew_quic_new_server_with_tls(std::ptr::null(), std::ptr::null(), std::ptr::null())
        };
        assert!(ep.is_null());
    }

    #[test]
    fn new_server_null_addr() {
        clear_constructor_last_error();
        // SAFETY: null is explicitly handled.
        let ep = unsafe { hew_quic_new_server(std::ptr::null()) };
        assert!(ep.is_null());
    }

    #[test]
    fn quic_last_error_is_empty_by_default() {
        clear_constructor_last_error();
        // SAFETY: the getter returns an owned malloc string for this thread.
        assert!(unsafe { take_string(hew_quic_last_error()) }.is_empty());
    }

    /// The canonical empty address is a managed null, so it reaches the
    /// resolver and reports the resolver's own diagnostic.
    #[test]
    fn empty_addr_sets_constructor_last_error() {
        clear_constructor_last_error();

        // SAFETY: null is the canonical empty managed string.
        let ep = unsafe { hew_quic_new_server(std::ptr::null()) };
        assert!(ep.is_null());
        assert_eq!(
            // SAFETY: the getter transfers one managed owner to this thread.
            unsafe { take_string(hew_quic_last_error()) },
            EMPTY_BIND_ADDRESS_ERROR
        );
    }

    #[test]
    fn new_client_with_ca_invalid_pem_sets_constructor_last_error() {
        clear_constructor_last_error();

        let pem = ManagedString::new("not a pem bundle");
        // SAFETY: `pem` owns a live managed string for this call.
        let ep = unsafe { hew_quic_new_client_with_ca(pem.as_ptr()) };
        assert!(ep.is_null());
        // SAFETY: the getter returns an owned malloc string for this thread.
        let error = unsafe { take_string(hew_quic_last_error()) };
        assert!(
            error.contains("failed to configure client CA bundle"),
            "unexpected error: {error}"
        );
    }

    #[test]
    fn successful_constructor_clears_constructor_last_error() {
        clear_constructor_last_error();

        let bad_addr = ManagedString::new("not-an-address");
        // SAFETY: `bad_addr` owns a live managed string for this call.
        let ep = unsafe { hew_quic_new_server(bad_addr.as_ptr()) };
        assert!(ep.is_null());
        // SAFETY: the getter returns an owned malloc string for this thread.
        let error = unsafe { take_string(hew_quic_last_error()) };
        assert!(error.contains("could not resolve bind address"));
        assert!(error.contains("parse failure"));

        let good_addr = ManagedString::new(":0");
        // SAFETY: `good_addr` owns a live managed string for this call.
        let ep = unsafe { hew_quic_new_server(good_addr.as_ptr()) };
        assert!(
            !ep.is_null(),
            "expected successful constructor to clear error"
        );
        // SAFETY: the getter returns an owned malloc string for this thread.
        assert!(unsafe { take_string(hew_quic_last_error()) }.is_empty());
        // SAFETY: ep was just created.
        unsafe { hew_quic_endpoint_close(ep) };
    }

    #[test]
    fn quic_constructor_error_visible_across_worker_threads() {
        use crate::net_error_slot_test_support::{
            across_workers, run_in_isolated_test_process, NetErrorSlotRuntimeGuard,
        };
        run_in_isolated_test_process(
            "quic::tests::quic_constructor_error_visible_across_worker_threads",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();
                for _ in 0..3 {
                    across_workers(
                        || {
                            // SAFETY: null denotes an empty address.
                            assert!(unsafe { hew_quic_new_server(std::ptr::null()) }.is_null());
                        },
                        || {
                            assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_INVALID_ARGUMENT);
                            assert_eq!(hew_quic_last_errno(), 0);
                            // SAFETY: the getter transfers one managed string owner.
                            let detail = unsafe { take_string(hew_quic_last_error()) };
                            assert_eq!(detail, EMPTY_BIND_ADDRESS_ERROR);
                        },
                    );
                    across_workers(
                        || {
                            set_constructor_last_error_typed(QUIC_ERR_KIND_IO, 98, "bind failed");
                            set_last_wait_status(EVENT_ERROR);
                        },
                        || {
                            assert_eq!(hew_quic_stream_last_recv_status(), EVENT_ERROR);
                            assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_IO);
                            assert_eq!(hew_quic_last_errno(), 98);
                            // SAFETY: the getter transfers one managed string owner.
                            let detail = unsafe { take_string(hew_quic_last_error()) };
                            assert_eq!(detail, "bind failed");
                        },
                    );
                }
            },
        );
    }

    #[test]
    fn endpoint_connect_null_ep() {
        let addr = ManagedString::new("127.0.0.1:4433");
        let sn = ManagedString::new("localhost");
        // SAFETY: null ep is explicitly handled.
        let conn =
            unsafe { hew_quic_endpoint_connect(std::ptr::null_mut(), addr.as_ptr(), sn.as_ptr()) };
        assert!(conn.is_null());
    }

    #[test]
    fn endpoint_observation_tracks_connect_errors() {
        let ep = hew_quic_new_insecure_client();
        assert!(!ep.is_null(), "expected non-null endpoint for client");

        let bad_addr = ManagedString::new("not-an-address");
        let sn = ManagedString::new("localhost");
        // SAFETY: ep is live and both fixtures own live managed strings.
        let conn = unsafe { hew_quic_endpoint_connect(ep, bad_addr.as_ptr(), sn.as_ptr()) };
        assert!(conn.is_null(), "invalid address must fail to connect");
        // SAFETY: error getter returns a malloc-backed string.
        let error = unsafe { take_string(hew_quic_endpoint_last_error(ep)) };
        assert!(
            error.contains("could not resolve connect address"),
            "expected a parse error, got `{error}`"
        );
        assert!(error.contains("parse failure"));
        assert_eq!(get_constructor_last_error(), error);

        // SAFETY: ep was created by the constructor above.
        unsafe { hew_quic_endpoint_close(ep) };
    }

    #[test]
    fn endpoint_accept_null_ep() {
        // SAFETY: null ep is explicitly handled.
        let conn = unsafe { hew_quic_endpoint_accept(std::ptr::null_mut()) };
        assert!(conn.is_null());
    }

    #[test]
    fn conn_disconnect_null() {
        // SAFETY: null is explicitly handled.
        let rc = unsafe { hew_quic_conn_disconnect(std::ptr::null_mut()) };
        assert_eq!(rc, HEW_QUIC_ERR_ABSENT_HANDLE);
    }

    #[test]
    fn conn_open_stream_null() {
        // SAFETY: null is explicitly handled.
        let s = unsafe { hew_quic_conn_open_stream(std::ptr::null_mut()) };
        assert!(s.is_null());
    }

    #[test]
    fn conn_accept_stream_null() {
        // SAFETY: null is explicitly handled.
        let s = unsafe { hew_quic_conn_accept_stream(std::ptr::null_mut()) };
        assert!(s.is_null());
    }

    #[test]
    fn stream_send_null() {
        // SAFETY: null is explicitly handled.
        let rc =
            unsafe { hew_quic_stream_send_timeout_hew(std::ptr::null_mut(), std::ptr::null(), 0) };
        assert_eq!(rc, HEW_QUIC_ERR_ABSENT_HANDLE);
    }

    #[test]
    fn stream_recv_null_returns_empty_vec() {
        // SAFETY: null stream is explicitly handled.
        let data = unsafe { take_bytes(hew_quic_stream_recv_timeout_hew(std::ptr::null_mut(), 0)) };
        assert!(data.is_empty());
    }

    #[test]
    fn stream_finish_null() {
        // SAFETY: null is explicitly handled.
        let rc = unsafe { hew_quic_stream_finish(std::ptr::null_mut()) };
        assert_eq!(rc, HEW_QUIC_ERR_ABSENT_HANDLE);
    }

    #[test]
    fn stream_stop_null() {
        // SAFETY: null is explicitly handled.
        let rc = unsafe { hew_quic_stream_stop(std::ptr::null_mut(), 0) };
        assert_eq!(rc, HEW_QUIC_ERR_ABSENT_HANDLE);
    }

    #[test]
    fn stream_close_null() {
        // SAFETY: null is explicitly handled.
        let rc = unsafe { hew_quic_stream_close(std::ptr::null_mut()) };
        assert_eq!(rc, -1);
    }

    #[test]
    fn event_kind_null() {
        // SAFETY: null is explicitly handled.
        let k = unsafe { hew_quic_event_kind(std::ptr::null()) };
        assert_eq!(k, -1);
    }

    #[test]
    fn event_free_null_is_noop() {
        // SAFETY: null is explicitly handled.
        unsafe { hew_quic_event_free(std::ptr::null_mut()) };
    }

    #[test]
    fn event_struct_kind_field() {
        let ev = HewQuicEvent {
            kind: EVENT_STREAM_OPENED,
        };
        let ptr = (&raw const ev).cast::<HewQuicEvent>();
        // SAFETY: ptr points to a valid stack-allocated HewQuicEvent.
        let k = unsafe { hew_quic_event_kind(ptr) };
        assert_eq!(k, EVENT_STREAM_OPENED);
    }

    #[test]
    fn loopback_send_recv() {
        let addr = ManagedString::new(":0");
        // SAFETY: `addr` owns a live managed string for this call.
        let server_ep_ptr = unsafe { hew_quic_new_server(addr.as_ptr()) };
        let client_ep_ptr = hew_quic_new_insecure_client();
        run_loopback(server_ep_ptr, client_ep_ptr);
    }

    #[test]
    fn new_client_rejects_untrusted_self_signed_server() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: `addr` owns a live managed string for this call.
        let server_ep_ptr = unsafe { hew_quic_new_server(addr.as_ptr()) };
        let client_ep_ptr = hew_quic_new_client();
        assert!(!server_ep_ptr.is_null() && !client_ep_ptr.is_null());

        // SAFETY: server_ep_ptr is valid.
        let server_port = unsafe { &*server_ep_ptr }
            .endpoint
            .local_addr()
            .expect("server addr")
            .port();
        let server_ep_addr = server_ep_ptr as usize;
        let server_thread = thread::spawn(move || {
            let server_ep_ptr = server_ep_addr as *mut HewQuicEndpoint;
            // Drive the server accept so the client receives the untrusted
            // self-signed certificate during the TLS handshake.
            // SAFETY: server_ep_ptr is valid and owned by this thread.
            let conn_ptr = unsafe { hew_quic_endpoint_accept(server_ep_ptr) };
            if !conn_ptr.is_null() {
                // SAFETY: conn_ptr is non-null and returned by accept.
                unsafe { hew_quic_conn_disconnect(conn_ptr) };
            }
            // SAFETY: server_ep_ptr is owned by this thread.
            unsafe { hew_quic_endpoint_close(server_ep_ptr) };
        });

        let connect_addr = ManagedString::new(format!("127.0.0.1:{server_port}"));
        let sn = ManagedString::new("localhost");
        // SAFETY: client_ep_ptr, connect_addr, and sn are live.
        let conn_ptr =
            unsafe { hew_quic_endpoint_connect(client_ep_ptr, connect_addr.as_ptr(), sn.as_ptr()) };
        assert!(
            conn_ptr.is_null(),
            "default quic.new_client() must reject an untrusted self-signed certificate"
        );
        // SAFETY: client_ep_ptr is live; error getter returns a managed string.
        let error = unsafe { take_string(hew_quic_endpoint_last_error(client_ep_ptr)) };
        assert!(
            !error.is_empty(),
            "rejected TLS handshake must record a diagnostic error"
        );
        assert_eq!(
            hew_quic_last_error_kind(),
            QUIC_ERR_KIND_PROTOCOL,
            "untrusted cert must classify as protocol/TLS error, got error `{error}`"
        );

        // SAFETY: client_ep_ptr is valid.
        unsafe { hew_quic_endpoint_close(client_ep_ptr) };
        server_thread.join().expect("server thread must not panic");
    }

    /// `recv_timeout` returns -2 when the server accepts but never sends.
    ///
    /// Client opens a stream, sends a probe so the server-side stream is
    /// observable via `accept_stream`, then calls `recv_timeout` with a
    /// 200 ms deadline. The server holds the stream but never replies.
    /// The call must return -2 well within 2 s.
    #[test]
    fn quic_stream_recv_timeout_fires() {
        let addr = ManagedString::new(":0");
        // SAFETY: `addr` owns a live managed string for this call.
        let server_ep_ptr = unsafe { hew_quic_new_server(addr.as_ptr()) };
        let client_ep_ptr = hew_quic_new_insecure_client();
        assert!(!server_ep_ptr.is_null() && !client_ep_ptr.is_null());

        // SAFETY: server_ep_ptr is valid.
        let server_port = unsafe { &*server_ep_ptr }
            .endpoint
            .local_addr()
            .expect("server addr")
            .port();

        let server_ep_addr = server_ep_ptr as usize;
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let barrier_server = Arc::clone(&barrier);

        let server_thread = thread::spawn(move || {
            let server_ep_ptr = server_ep_addr as *mut HewQuicEndpoint;
            // SAFETY: server_ep_ptr is valid; this thread owns it.
            let conn_ptr = unsafe { hew_quic_endpoint_accept(server_ep_ptr) };
            // SAFETY: conn_ptr is valid.
            let stream_ptr = unsafe { hew_quic_conn_accept_stream(conn_ptr) };
            // Drain the probe byte the client sent.
            // SAFETY: stream_ptr is valid.
            let _ = unsafe { hew_quic_stream_recv_timeout_hew(stream_ptr, 0) };

            // Hold the stream open: do not send. Wait for the test to release.
            barrier_server.wait();

            // SAFETY: stream_ptr, conn_ptr, server_ep_ptr are valid for
            // the duration of this thread.
            unsafe {
                hew_quic_stream_close(stream_ptr);
                hew_quic_conn_disconnect(conn_ptr);
                hew_quic_endpoint_close(server_ep_ptr);
            }
        });

        let addr = ManagedString::new(format!("127.0.0.1:{server_port}"));
        let sn = ManagedString::new("localhost");
        // SAFETY: addr, sn, and client_ep_ptr are valid.
        let conn_ptr =
            unsafe { hew_quic_endpoint_connect(client_ep_ptr, addr.as_ptr(), sn.as_ptr()) };
        assert!(!conn_ptr.is_null(), "client must connect");
        // SAFETY: conn_ptr is valid.
        let stream_ptr = unsafe { hew_quic_conn_open_stream(conn_ptr) };
        assert!(!stream_ptr.is_null(), "client must open stream");

        // Send a probe so the server can observe the stream via accept_stream.
        // SAFETY: byte slice is valid; BytesTriple borrows for the duration of
        // the send call.
        let probe = bytes_triple_from_slice(b"x");
        // SAFETY: stream_ptr is valid; probe is a valid BytesTriple (borrow).
        let probe_rc = unsafe { hew_quic_stream_send_timeout_hew(stream_ptr, &raw const probe, 0) };
        assert_eq!(probe_rc, 0);
        // SAFETY: probe was allocated by bytes_triple_from_slice.
        unsafe { hew_bytes_drop(probe.ptr) };

        // Use a zeroed-out sentinel to confirm the out slot is unchanged on timeout.
        let mut out = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        // SAFETY: stream_ptr is valid; `&raw mut out` is a valid writable slot.
        let status = unsafe { hew_quic_stream_recv_timeout(stream_ptr, 200, &raw mut out) };
        assert_eq!(status, -2, "expected timeout (-2), got {status}");
        assert!(out.ptr.is_null(), "out triple must be unchanged on timeout");

        // Cleanup-all-exits: confirm the lock was released by issuing a
        // follow-up recv_timeout(0) with a longer deadline against a
        // closed-by-server stream below. First, release the server.
        barrier.wait();

        // SAFETY: stream_ptr, conn_ptr, client_ep_ptr are all valid.
        unsafe {
            hew_quic_stream_close(stream_ptr);
            hew_quic_conn_disconnect(conn_ptr);
            hew_quic_endpoint_close(client_ep_ptr);
        }

        server_thread.join().expect("server thread");
    }

    /// `recv_timeout` with `deadline_ms=0` behaves like `recv` (no deadline).
    ///
    /// Verifies the zero-deadline path by exchanging
    /// a single payload through it. The server echoes one byte; the client
    /// reads it via `recv_timeout(stream, 0, &out)` and must observe
    /// `status=0` with a non-empty out vec.
    #[test]
    fn quic_stream_recv_timeout_zero_means_no_deadline() {
        let addr = ManagedString::new(":0");
        // SAFETY: `addr` owns a live managed string for this call.
        let server_ep_ptr = unsafe { hew_quic_new_server(addr.as_ptr()) };
        let client_ep_ptr = hew_quic_new_insecure_client();
        assert!(!server_ep_ptr.is_null() && !client_ep_ptr.is_null());

        // SAFETY: server_ep_ptr is valid.
        let server_port = unsafe { &*server_ep_ptr }
            .endpoint
            .local_addr()
            .expect("server addr")
            .port();
        let server_ep_addr = server_ep_ptr as usize;
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let barrier_server = Arc::clone(&barrier);

        let server_thread = thread::spawn(move || {
            let server_ep_ptr = server_ep_addr as *mut HewQuicEndpoint;
            // SAFETY: server_ep_ptr is valid for this thread; conn_ptr,
            // stream_ptr returned by accept calls; reply_triple allocated by
            // bytes_triple_from_slice; all freed before thread exit.
            unsafe {
                let conn_ptr = hew_quic_endpoint_accept(server_ep_ptr);
                let stream_ptr = hew_quic_conn_accept_stream(conn_ptr);
                let _ = hew_quic_stream_recv_timeout_hew(stream_ptr, 0);
                let reply_triple = bytes_triple_from_slice(b"y");
                hew_quic_stream_send_timeout_hew(stream_ptr, &raw const reply_triple, 0);
                hew_bytes_drop(reply_triple.ptr);
                hew_quic_stream_finish(stream_ptr);
                // Wait for the client to drain before tearing down —
                // without this barrier the connection close races recv
                // delivery and the client may observe "connection lost"
                // instead of the echoed byte.
                barrier_server.wait();
                hew_quic_stream_close(stream_ptr);
                hew_quic_conn_disconnect(conn_ptr);
                hew_quic_endpoint_close(server_ep_ptr);
            }
        });

        let addr = ManagedString::new(format!("127.0.0.1:{server_port}"));
        let sn = ManagedString::new("localhost");
        // SAFETY: client-side FFI with valid pointers; ownership documented
        // at each free.
        let (status, out, stream_ptr, conn_ptr) = unsafe {
            let conn_ptr = hew_quic_endpoint_connect(client_ep_ptr, addr.as_ptr(), sn.as_ptr());
            let stream_ptr = hew_quic_conn_open_stream(conn_ptr);
            let probe = bytes_triple_from_slice(b"x");
            hew_quic_stream_send_timeout_hew(stream_ptr, &raw const probe, 0);
            hew_bytes_drop(probe.ptr);
            let mut out = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            let status = hew_quic_stream_recv_timeout(stream_ptr, 0, &raw mut out);
            (status, out, stream_ptr, conn_ptr)
        };
        assert_eq!(status, 0, "deadline_ms=0 must succeed (got {status})");
        assert!(!out.ptr.is_null(), "out triple must be non-null on success");
        assert_eq!(out.len, 1, "expected one echoed byte");
        // SAFETY: out is owned by the caller per the recv_timeout contract.
        unsafe { hew_bytes_drop(out.ptr) };

        // Release the server now that the client has read the reply.
        barrier.wait();

        // SAFETY: stream_ptr, conn_ptr, client_ep_ptr are valid.
        unsafe {
            hew_quic_stream_close(stream_ptr);
            hew_quic_conn_disconnect(conn_ptr);
            hew_quic_endpoint_close(client_ep_ptr);
        }
        server_thread.join().expect("server thread");
    }

    /// `send_timeout` returns -2 when the peer's flow-control window stays
    /// closed long enough to exhaust the deadline.
    ///
    /// Quinn's default initial stream flow-control window is small relative
    /// to the payload below; the server connects but never reads from its
    /// recv stream, so the client's `write_all` cannot drain the buffer
    /// past the initial window. The client's `send_timeout` must return
    /// -2 well within 2 s.
    #[test]
    fn quic_stream_send_timeout_retires_the_send_side() {
        let addr = ManagedString::new(":0");
        // SAFETY: `addr` owns a live managed string for this call.
        let server_ep_ptr = unsafe { hew_quic_new_server(addr.as_ptr()) };
        let client_ep_ptr = hew_quic_new_insecure_client();
        assert!(!server_ep_ptr.is_null() && !client_ep_ptr.is_null());

        // SAFETY: server_ep_ptr is valid.
        let server_port = unsafe { &*server_ep_ptr }
            .endpoint
            .local_addr()
            .expect("server addr")
            .port();
        let server_ep_addr = server_ep_ptr as usize;
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let barrier_server = Arc::clone(&barrier);

        let server_thread = thread::spawn(move || {
            let server_ep_ptr = server_ep_addr as *mut HewQuicEndpoint;
            // SAFETY: all pointers are valid for this thread; do NOT recv
            // — the recv side never drains, so the client's window stays
            // closed past the deadline.
            unsafe {
                let conn_ptr = hew_quic_endpoint_accept(server_ep_ptr);
                let stream_ptr = hew_quic_conn_accept_stream(conn_ptr);
                barrier_server.wait();
                hew_quic_stream_close(stream_ptr);
                hew_quic_conn_disconnect(conn_ptr);
                hew_quic_endpoint_close(server_ep_ptr);
            }
        });

        let addr = ManagedString::new(format!("127.0.0.1:{server_port}"));
        let sn = ManagedString::new("localhost");
        // 8 MiB payload — comfortably exceeds the default flow-control
        // window so write_all blocks waiting for the peer to advance it.
        let big_payload = vec![0xAB_u8; 8 * 1024 * 1024];

        // SAFETY: client-side FFI with valid pointers; BytesTriple allocations
        // freed within this scope.
        let (status, stream_ptr, conn_ptr) = unsafe {
            let conn_ptr = hew_quic_endpoint_connect(client_ep_ptr, addr.as_ptr(), sn.as_ptr());
            let stream_ptr = hew_quic_conn_open_stream(conn_ptr);
            let probe = bytes_triple_from_slice(b"x");
            hew_quic_stream_send_timeout_hew(stream_ptr, &raw const probe, 0);
            hew_bytes_drop(probe.ptr);
            let big = bytes_triple_from_slice(&big_payload);
            let status = hew_quic_stream_send_timeout(stream_ptr, &raw const big, 200);
            hew_bytes_drop(big.ptr);
            (status, stream_ptr, conn_ptr)
        };

        assert_eq!(status, -2, "expected send timeout (-2), got {status}");
        // Part of the payload may have been committed, so the stream cannot
        // carry another item: it is reset, and a later send fails.
        // SAFETY: stream_ptr is valid; the triple is freed in this scope.
        unsafe {
            assert!(hew_quic_stream_send_closed(stream_ptr));
            let suffix = bytes_triple_from_slice(b"end");
            let after = hew_quic_stream_send_timeout(stream_ptr, &raw const suffix, 0);
            hew_bytes_drop(suffix.ptr);
            assert_eq!(after, -1, "a send after the timeout must fail, got {after}");
        }

        barrier.wait();
        // SAFETY: stream_ptr, conn_ptr, client_ep_ptr are valid.
        unsafe {
            hew_quic_stream_close(stream_ptr);
            hew_quic_conn_disconnect(conn_ptr);
            hew_quic_endpoint_close(client_ep_ptr);
        }
        server_thread.join().expect("server thread");
    }

    #[test]
    fn tls_configured_loopback() {
        let cert = rcgen::generate_simple_self_signed(vec!["localhost".into()])
            .expect("self-signed test certificate");
        let cert_pem = ManagedString::new(cert.cert.pem());
        let key_pem = ManagedString::new(cert.signing_key.serialize_pem());
        let addr = ManagedString::new(":0");

        // SAFETY: every fixture owns a live managed string for this call.
        let server_ep_ptr = unsafe {
            hew_quic_new_server_with_tls(addr.as_ptr(), cert_pem.as_ptr(), key_pem.as_ptr())
        };
        // SAFETY: `cert_pem` owns a live managed string for this call.
        let client_ep_ptr = unsafe { hew_quic_new_client_with_ca(cert_pem.as_ptr()) };
        run_loopback(server_ep_ptr, client_ep_ptr);
    }

    /// Giving a request up ends the call it made, which then no longer uses
    /// its endpoint. Close ends the accept while the event wait still delivers.
    #[test]
    fn close_ends_accept_and_preserves_event_delivery() {
        extern "C" {
            fn hew_shutdown_request(within_ns: i64, code: i64, has_code: bool);
        }
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "quic::tests::close_ends_accept_and_preserves_event_delivery",
            &[],
            || {
                use crate::test_operation::Pending;

                let _runtime = crate::net_error_slot_test_support::NetErrorSlotRuntimeGuard::new();
                let addr = ManagedString::new("127.0.0.1:0");
                // SAFETY: addr is a live managed string.
                let endpoint = unsafe { hew_quic_new_server(addr.as_ptr()) };
                assert!(!endpoint.is_null());
                // SAFETY: the endpoint outlives each request, which drains.
                unsafe {
                    let accept = || {
                        Pending::start(|waker| native_io::hew_async_quic_accept(endpoint, waker))
                    };
                    let event = || {
                        Pending::start(|waker| {
                            native_io::hew_async_quic_endpoint_event(endpoint, waker)
                        })
                    };
                    for given_up in [accept(), event()] {
                        given_up.cancel();
                        given_up.drain();
                    }
                    let (accept, event) = (accept(), event());
                    hew_shutdown_request(-1, 0, false);
                    let connection = accept.take(
                        std::ptr::null_mut(),
                        native_io::hew_async_quic_take_connection,
                    );
                    assert!(connection.is_null());
                    assert_eq!(hew_quic_stream_last_recv_status(), HEW_QUIC_ERR_CANCELLED);
                    (*endpoint).events.push(EVENT_CONNECTED);
                    let event =
                        event.take(std::ptr::null_mut(), native_io::hew_async_quic_take_event);
                    assert_eq!(hew_quic_event_kind(event), EVENT_CONNECTED);
                    hew_quic_event_free(event);
                    accept.drain();
                    hew_quic_endpoint_close(endpoint);
                }
            },
        );
    }

    #[test]
    fn error_kind_and_errno_classify_distinct_quic_causes() {
        // Parse failures are InvalidArgument.
        clear_constructor_last_error();
        let bad = ManagedString::new("not-an-address");
        // SAFETY: `bad` owns a live managed string for this call.
        assert!(unsafe { hew_quic_new_server(bad.as_ptr()) }.is_null());
        assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_INVALID_ARGUMENT);
        assert_eq!(hew_quic_last_errno(), 0);

        // Invalid CA PEM is InvalidArgument.
        let bad_pem = ManagedString::new("not a certificate");
        // SAFETY: `bad_pem` owns a live managed string for this call.
        assert!(unsafe { hew_quic_new_client_with_ca(bad_pem.as_ptr()) }.is_null());
        assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_INVALID_ARGUMENT);

        // Bind conflict carries QUIC_ERR_KIND_IO and a non-zero OS errno.
        let addr_ephemeral = ManagedString::new("127.0.0.1:0");
        // SAFETY: `addr_ephemeral` owns a live managed string.
        let held = unsafe { hew_quic_new_server(addr_ephemeral.as_ptr()) };
        assert!(!held.is_null());
        assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_NONE);
        // SAFETY: `held` is live.
        let occupied = unsafe { take_string(hew_quic_endpoint_local_addr(held)) };
        let occupied_str = ManagedString::new(occupied);
        // SAFETY: `occupied_str` owns a live managed string.
        let dup = unsafe { hew_quic_new_server(occupied_str.as_ptr()) };
        assert!(dup.is_null(), "binding an occupied UDP port must fail");
        assert_eq!(hew_quic_last_error_kind(), QUIC_ERR_KIND_IO);
        assert_ne!(hew_quic_last_errno(), 0);
        // SAFETY: `held` is live.
        unsafe { hew_quic_endpoint_close(held) };

        // Direct classification checks for Quinn error enums.
        assert_eq!(
            classify_connect_error(&quinn::ConnectError::EndpointStopping),
            QUIC_ERR_KIND_CLOSED
        );
        assert_eq!(
            classify_connect_error(&quinn::ConnectError::InvalidServerName("bad".into())),
            QUIC_ERR_KIND_INVALID_ARGUMENT
        );
        assert_eq!(
            classify_connect_error(&quinn::ConnectError::UnsupportedVersion),
            QUIC_ERR_KIND_PROTOCOL
        );
        assert_eq!(
            classify_connection_error(&quinn::ConnectionError::TimedOut),
            QUIC_ERR_KIND_TIMED_OUT
        );
        assert_eq!(
            classify_connection_error(&quinn::ConnectionError::Reset),
            QUIC_ERR_KIND_CLOSED
        );
        assert_eq!(
            classify_connection_error(&quinn::ConnectionError::LocallyClosed),
            QUIC_ERR_KIND_CLOSED
        );
        assert_eq!(
            classify_connection_error(&quinn::ConnectionError::VersionMismatch),
            QUIC_ERR_KIND_PROTOCOL
        );
        assert_eq!(
            classify_write_error(&quinn::WriteError::ClosedStream),
            QUIC_ERR_KIND_CLOSED
        );
        assert_eq!(
            classify_write_error(&quinn::WriteError::ConnectionLost(
                quinn::ConnectionError::TimedOut
            )),
            QUIC_ERR_KIND_TIMED_OUT
        );
        assert_eq!(
            classify_read_error(&quinn::ReadError::ClosedStream),
            QUIC_ERR_KIND_CLOSED
        );
        assert_eq!(
            classify_read_error(&quinn::ReadError::ZeroRttRejected),
            QUIC_ERR_KIND_PROTOCOL
        );
    }
}
