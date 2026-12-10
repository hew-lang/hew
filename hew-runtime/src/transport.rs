//! Network transport abstraction with TCP and Unix socket implementations.
//!
//! Provides a vtable-based transport interface (`HewTransportOps`) and two
//! concrete implementations (TCP, Unix). Distributed actor traffic goes
//! through the connection manager and its authenticated channel claims.
//!
//! The TCP and Unix transports use length-prefixed (4-byte little-endian)
//! framing for send/recv. Connections are stored in a fixed-size array.

use std::ffi::{c_char, c_int, c_void, CStr};
use std::io::{ErrorKind, Read, Write};
use std::net::{Shutdown, SocketAddr, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::{
    atomic::{AtomicBool, AtomicU64, Ordering},
    Arc, OnceLock,
};

use crate::lifetime::poison_safe::PoisonSafeRw;

use socket2::{Domain, Protocol, SockAddr, Socket, Type};

use crate::reactor::{IoObject, Slot};
use crate::set_last_error;

/// One budget covers a synchronous dial and its authenticated admission. The
/// scoped context crosses the C transport vtable without changing its ABI;
/// newly spawned connection readers do not inherit it.
pub(crate) const CONNECTION_ATTEMPT_TIMEOUT: std::time::Duration =
    std::time::Duration::from_secs(2);

thread_local! {
    static CONNECTION_ATTEMPT_DEADLINE: std::cell::Cell<crate::request_deadline::RequestDeadline> = const {
        std::cell::Cell::new(crate::request_deadline::RequestDeadline::from_raw(-1))
    };
}

pub(crate) fn with_connection_attempt_deadline<T>(action: impl FnOnce() -> T) -> T {
    use crate::request_deadline::RequestDeadline;
    struct Restore(RequestDeadline);
    impl Drop for Restore {
        fn drop(&mut self) {
            CONNECTION_ATTEMPT_DEADLINE.set(self.0);
        }
    }
    let previous = CONNECTION_ATTEMPT_DEADLINE.get();
    let _restore = Restore(previous);
    let budget_ns = i64::try_from(CONNECTION_ATTEMPT_TIMEOUT.as_nanos()).unwrap_or(i64::MAX);
    CONNECTION_ATTEMPT_DEADLINE.set(
        RequestDeadline::after(budget_ns)
            .earlier(RequestDeadline::current())
            .earlier(previous),
    );
    action()
}

pub(crate) fn connection_attempt_remaining() -> Option<std::time::Duration> {
    CONNECTION_ATTEMPT_DEADLINE
        .get()
        .remaining()
        .map(|remaining| std::time::Duration::from_nanos(u64::try_from(remaining).unwrap_or(0)))
}

/// Bound each framed syscall by the remaining absolute attempt budget, so a
/// peer sending one byte at a time cannot extend authentication indefinitely.
fn attempt_socket_timeout(sock: &Socket, read: bool) -> std::io::Result<()> {
    let remaining = connection_attempt_remaining();
    if remaining.is_some_and(|remaining| remaining.is_zero()) {
        return Err(std::io::Error::new(
            ErrorKind::TimedOut,
            "connection attempt deadline",
        ));
    }
    if read {
        sock.set_read_timeout(remaining)
    } else {
        sock.set_write_timeout(remaining)
    }
}

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------

/// Invalid connection sentinel.
pub const HEW_CONN_INVALID: c_int = -1;

/// Maximum number of connections stored per transport.
pub(crate) const MAX_CONNS: usize = 64;
/// Maximum accepted framed payload size (16 MiB).
///
/// Shared with the deterministic simulated transport.
pub(crate) const MAX_FRAME_SIZE: usize = 16 * 1024 * 1024;

// ---------------------------------------------------------------------------
// Transport vtable
// ---------------------------------------------------------------------------

/// Function-pointer vtable for pluggable transports.
#[repr(C)]
#[derive(Debug)]
pub struct HewTransportOps {
    pub connect: Option<unsafe extern "C" fn(*mut c_void, *const c_char) -> c_int>,
    pub listen: Option<unsafe extern "C" fn(*mut c_void, *const c_char) -> c_int>,
    pub accept: Option<unsafe extern "C" fn(*mut c_void, c_int) -> c_int>,
    pub send: Option<unsafe extern "C" fn(*mut c_void, c_int, *const c_void, usize) -> c_int>,
    /// Receive one frame. A positive result above capacity requests a larger
    /// buffer: no payload bytes were consumed or written, and the transport
    /// retains the checked header for retry. Errors return a negative result.
    pub recv: Option<unsafe extern "C" fn(*mut c_void, c_int, *mut c_void, usize) -> c_int>,
    pub close_conn: Option<unsafe extern "C" fn(*mut c_void, c_int)>,
    pub destroy: Option<unsafe extern "C" fn(*mut c_void)>,
}

/// Transport handle: ops vtable + opaque implementation pointer.
#[repr(C)]
#[derive(Debug)]
pub struct HewTransport {
    pub ops: *const HewTransportOps,
    pub r#impl: *mut c_void,
}

// SAFETY: Transport handles are passed between threads in the node layer.
// The implementations use `Mutex` or fd-based I/O which is thread-safe.
unsafe impl Send for HewTransport {}
// SAFETY: Concurrent access is serialised by the node's mutex.
unsafe impl Sync for HewTransport {}

// ===========================================================================
// TCP transport
// ===========================================================================

// WASM-TODO(tcp-networking): TcpCounters always returns zeros on WASM; no TCP transport.
#[derive(Debug, Default)]
struct TcpCounters {
    bytes_read: AtomicU64,
    bytes_written: AtomicU64,
    accept_count: AtomicU64,
    connect_count: AtomicU64,
    /// Counts syscall-level TCP failures from `hew_tcp_read`, `hew_tcp_write`,
    /// `hew_tcp_accept`, and `hew_tcp_connect`. `WouldBlock`, `Interrupted`,
    /// and `TimedOut` are expected non-failure outcomes (the latter for
    /// user-configured socket read/write timeouts, which surface as
    /// `ErrorKind::TimedOut` on Windows) and do not increment this counter.
    error_count: AtomicU64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TcpCountersSnapshot {
    pub bytes_read: u64,
    pub bytes_written: u64,
    pub accept_count: u64,
    pub connect_count: u64,
    pub error_count: u64,
}

fn tcp_counters() -> &'static TcpCounters {
    static TCP_COUNTERS: OnceLock<TcpCounters> = OnceLock::new();
    TCP_COUNTERS.get_or_init(TcpCounters::default)
}

#[must_use]
pub fn tcp_counters_snapshot() -> TcpCountersSnapshot {
    let counters = tcp_counters();
    TcpCountersSnapshot {
        bytes_read: counters.bytes_read.load(Ordering::Relaxed),
        bytes_written: counters.bytes_written.load(Ordering::Relaxed),
        accept_count: counters.accept_count.load(Ordering::Relaxed),
        connect_count: counters.connect_count.load(Ordering::Relaxed),
        error_count: counters.error_count.load(Ordering::Relaxed),
    }
}

pub(crate) fn count_read(bytes: usize) {
    tcp_counters()
        .bytes_read
        .fetch_add(bytes as u64, Ordering::Relaxed);
}

pub(crate) fn count_written(bytes: usize) {
    tcp_counters()
        .bytes_written
        .fetch_add(bytes as u64, Ordering::Relaxed);
}

pub(crate) fn count_accept() {
    tcp_counters().accept_count.fetch_add(1, Ordering::Relaxed);
}

pub(crate) fn record_tcp_error_kind(kind: ErrorKind) {
    if !matches!(
        kind,
        ErrorKind::WouldBlock | ErrorKind::Interrupted | ErrorKind::TimedOut
    ) {
        tcp_counters().error_count.fetch_add(1, Ordering::Relaxed);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ConnLookupError {
    Poisoned { transport: &'static str },
}

fn report_conn_table_poison(
    transport: &'static str,
    reported: &AtomicBool,
    action: &'static str,
    conn: Option<c_int>,
) {
    let message = match conn {
        Some(conn) => {
            format!("{transport} transport connection table poisoned while {action} conn {conn}")
        }
        None => format!("{transport} transport connection table poisoned while {action}"),
    };
    if !reported.swap(true, Ordering::Relaxed) {
        tracing::error!(transport, action, conn_id = ?conn, "{message}");
    }
    set_last_error(message);
}

/// Fixed-size socket slots shared by TCP and Unix transports.
struct SocketSlots {
    transport: &'static str,
    conns: PoisonSafeRw<Vec<Option<Socket>>>,
    conn_poison_reported: AtomicBool,
}

impl SocketSlots {
    fn new(transport: &'static str) -> Self {
        Self {
            transport,
            conns: PoisonSafeRw::new((0..MAX_CONNS).map(|_| None).collect()),
            conn_poison_reported: AtomicBool::new(false),
        }
    }

    fn store_conn(&self, sock: Socket) -> c_int {
        // macOS parity: mark the socket SO_NOSIGPIPE so a broken-pipe write
        // fails closed with EPIPE instead of raising SIGPIPE (no-op elsewhere;
        // Linux uses MSG_NOSIGNAL in framed_send).
        suppress_sigpipe(&sock);
        if let Ok(conn) = self.conns.write(|conns| {
            for (i, slot) in conns.iter_mut().enumerate() {
                if slot.is_none() {
                    *slot = Some(sock);
                    #[expect(
                        clippy::cast_possible_truncation,
                        reason = "MAX_CONNS fits in c_int"
                    )]
                    #[expect(clippy::cast_possible_wrap, reason = "MAX_CONNS fits in c_int")]
                    return i as c_int;
                }
            }
            HEW_CONN_INVALID
        }) {
            conn
        } else {
            report_conn_table_poison(
                self.transport,
                &self.conn_poison_reported,
                "storing conn",
                None,
            );
            HEW_CONN_INVALID
        }
    }

    /// The remote address of connection `id`, without duplicating its socket.
    fn peer_addr(&self, id: c_int) -> Option<SocketAddr> {
        let idx = usize::try_from(id).ok()?;
        self.conns
            .read(|conns| {
                conns
                    .get(idx)
                    .and_then(Option::as_ref)
                    .and_then(|sock| sock.peer_addr().ok())
            })
            .ok()
            .flatten()
            .and_then(|addr| addr.as_socket())
    }

    fn get_conn(&self, id: c_int) -> Result<Option<Socket>, ConnLookupError> {
        if id < 0 {
            return Ok(None);
        }
        #[expect(clippy::cast_sign_loss, reason = "guarded by id >= 0")]
        let idx = id as usize;
        self.conns
            .read(|conns| {
                conns
                    .get(idx)
                    .and_then(Option::as_ref)
                    .and_then(|sock| sock.try_clone().ok())
            })
            .map_err(|_| {
                report_conn_table_poison(
                    self.transport,
                    &self.conn_poison_reported,
                    "looking up",
                    Some(id),
                );
                ConnLookupError::Poisoned {
                    transport: self.transport,
                }
            })
    }

    fn remove_conn(&self, id: c_int) {
        if id >= 0 {
            #[expect(clippy::cast_sign_loss, reason = "guarded by id >= 0")]
            let idx = id as usize;
            if idx < MAX_CONNS
                && self
                    .conns
                    .write(|conns| {
                        // Shutdown the socket before dropping it so that any
                        // cloned file descriptors (held by reader threads) are
                        // woken from blocking recv calls. Without this, dropping
                        // only decrements the refcount and the clone keeps the
                        // socket alive, causing join() on the reader thread to
                        // deadlock.
                        if let Some(ref sock) = conns[idx] {
                            wake_blocked_io(sock);
                        }
                        conns[idx] = None;
                    })
                    .is_err()
            {
                report_conn_table_poison(
                    self.transport,
                    &self.conn_poison_reported,
                    "removing conn",
                    Some(id),
                );
            }
        }
    }

    /// Wake every blocked read and write on this table's sockets without
    /// releasing a slot: each owner still closes its own handle, so no id can
    /// be recycled under it. Holding the write lock orders this sweep against
    /// [`Self::store_conn`]; a socket stored afterwards belongs to an
    /// admission that next observes the manager's shutdown flag.
    fn cancel_all(&self) {
        if self
            .conns
            .write(|conns| conns.iter().flatten().for_each(wake_blocked_io))
            .is_err()
        {
            report_conn_table_poison(
                self.transport,
                &self.conn_poison_reported,
                "cancelling conns",
                None,
            );
        }
    }
}

/// Refuse further traffic on `sock` and wake any thread blocked on one of its
/// duplicates, which shares the open file description.
fn wake_blocked_io(sock: &Socket) {
    let _ = sock.shutdown(Shutdown::Both);
    #[cfg(windows)]
    {
        use std::os::windows::io::AsRawSocket;
        use windows_sys::Win32::Foundation::ERROR_NOT_FOUND;
        use windows_sys::Win32::System::IO::CancelIoEx;

        // Winsock shutdown refuses future reads but does not wake an
        // already-blocking recv. Cancel its pending I/O after shutdown closes
        // that race.
        // SAFETY: the caller holds this live socket, and each in-flight read
        // retains its own duplicate.
        let cancelled =
            unsafe { CancelIoEx(sock.as_raw_socket() as *mut c_void, std::ptr::null()) };
        if cancelled == 0 {
            let error = std::io::Error::last_os_error();
            if error.raw_os_error() != Some(ERROR_NOT_FOUND.cast_signed()) {
                let message = format!("transport socket cancellation failed: {error}");
                tracing::error!("{message}");
                set_last_error(message);
            }
        }
    }
}

/// Internal state for the TCP transport.
struct TcpTransport {
    listen_sock: Option<Socket>,
    slots: SocketSlots,
}

impl TcpTransport {
    fn new() -> Self {
        Self {
            listen_sock: None,
            slots: SocketSlots::new("tcp"),
        }
    }
}

impl Drop for TcpTransport {
    fn drop(&mut self) {
        if let Some(listener) = &self.listen_sock {
            crate::reactor::stop_listening(listener);
        }
    }
}

/// Parse a "host:port" address string.
fn parse_host_port(addr: &str) -> Option<SocketAddr> {
    addr.parse::<SocketAddr>().ok()
}

/// Extra `send(2)` flags for [`framed_send`].
///
/// On Linux/Android, `MSG_NOSIGNAL` suppresses `SIGPIPE` for THIS send even if
/// the process-wide disposition were ever reset — a belt-and-suspenders partner
/// to the `hew_sched_init` process-wide SIGPIPE ignore, so a broken-pipe write
/// returns `EPIPE` (surfacing as a typed fail-closed error) instead of killing
/// the process. macOS/iOS have no `MSG_NOSIGNAL`; they get the equivalent via
/// the `SO_NOSIGPIPE` socket option set in [`suppress_sigpipe`]. Windows has no
/// `SIGPIPE`.
#[cfg(any(target_os = "linux", target_os = "android"))]
const FRAMED_SEND_FLAGS: c_int = libc::MSG_NOSIGNAL;
#[cfg(not(any(target_os = "linux", target_os = "android")))]
const FRAMED_SEND_FLAGS: c_int = 0;

/// Suppress `SIGPIPE` for writes on a stored connection socket (macOS parity).
///
/// macOS/iOS/tvOS/watchOS have no `MSG_NOSIGNAL` send flag, so the Linux
/// [`FRAMED_SEND_FLAGS`] path has no analogue there; instead the `SO_NOSIGPIPE`
/// socket option is set once, at connection-store time, so a broken-pipe write
/// on this socket returns `EPIPE` rather than raising `SIGPIPE`. This is
/// defense-in-depth behind the process-wide SIGPIPE ignore installed in
/// `hew_sched_init`. No-op on platforms without `SO_NOSIGPIPE`.
#[cfg(any(
    target_os = "macos",
    target_os = "ios",
    target_os = "tvos",
    target_os = "watchos"
))]
fn suppress_sigpipe(sock: &Socket) {
    use std::os::fd::AsRawFd;
    let enable: c_int = 1;
    // SAFETY: `sock` owns a valid file descriptor for the duration of this call.
    // `SO_NOSIGPIPE` at `SOL_SOCKET` takes an `int`-sized option value; a failure
    // is non-fatal (the process-wide ignore still applies), so the result is
    // intentionally not surfaced.
    unsafe {
        libc::setsockopt(
            sock.as_raw_fd(),
            libc::SOL_SOCKET,
            libc::SO_NOSIGPIPE,
            (&raw const enable).cast(),
            #[expect(
                clippy::cast_possible_truncation,
                reason = "sizeof(c_int) is 4, fits in socklen_t (u32)"
            )]
            {
                std::mem::size_of::<c_int>() as libc::socklen_t
            },
        );
    }
}

/// No-op on platforms without `SO_NOSIGPIPE` (Linux/Android use
/// [`FRAMED_SEND_FLAGS`] `MSG_NOSIGNAL`; Windows has no `SIGPIPE`).
#[cfg(not(any(
    target_os = "macos",
    target_os = "ios",
    target_os = "tvos",
    target_os = "watchos"
)))]
fn suppress_sigpipe(_sock: &Socket) {}

/// Send exactly `buf` bytes over a socket with length-prefixed framing.
fn framed_send(sock: &Socket, data: &[u8]) -> c_int {
    if data.len() > MAX_FRAME_SIZE {
        set_last_error(format!(
            "transport framed_send: frame exceeds max size ({} > {MAX_FRAME_SIZE})",
            data.len()
        ));
        return -1;
    }
    let frame_len = u32::try_from(data.len())
        .unwrap_or_else(|_| unreachable!("frame size is bounded by MAX_FRAME_SIZE"));
    let header = frame_len.to_le_bytes();

    // Write header. `send_with_flags` (not `write`) so `MSG_NOSIGNAL` can
    // suppress SIGPIPE on Linux; on macOS the socket carries `SO_NOSIGPIPE`
    // (see `suppress_sigpipe`). Either way a broken pipe returns `EPIPE` here
    // instead of killing the process, and we fail closed with `-1`.
    let mut written = 0usize;
    while written < 4 {
        if let Err(error) = attempt_socket_timeout(sock, false) {
            set_last_error(format!("transport authentication: {error}"));
            return -1;
        }
        match sock.send_with_flags(&header[written..], FRAMED_SEND_FLAGS) {
            Ok(0) => {
                set_last_error("transport framed_send: peer closed while writing header");
                return -1;
            }
            Err(e) => {
                set_last_error(format!("transport framed_send: header write failed: {e}"));
                return -1;
            }
            Ok(n) => written += n,
        }
    }
    // Write payload.
    written = 0;
    while written < data.len() {
        if let Err(error) = attempt_socket_timeout(sock, false) {
            set_last_error(format!("transport authentication: {error}"));
            return -1;
        }
        match sock.send_with_flags(&data[written..], FRAMED_SEND_FLAGS) {
            Ok(0) => {
                set_last_error("transport framed_send: peer closed while writing payload");
                return -1;
            }
            Err(e) => {
                set_last_error(format!("transport framed_send: payload write failed: {e}"));
                return -1;
            }
            Ok(n) => written += n,
        }
    }
    c_int::try_from(data.len())
        .unwrap_or_else(|_| unreachable!("frame size is bounded by MAX_FRAME_SIZE"))
}

/// Receive a length-prefixed frame into `buf`. Returns bytes read or -1.
fn framed_recv(sock: &Socket, buf: &mut [u8]) -> c_int {
    // Read 4-byte LE length.
    let mut header = [0u8; 4];
    let mut read_count = 0usize;
    while read_count < 4 {
        if let Err(error) = attempt_socket_timeout(sock, true) {
            set_last_error(format!("transport authentication: {error}"));
            return -1;
        }
        match (&*sock).read(&mut header[read_count..]) {
            Ok(0) => {
                set_last_error("transport framed_recv: peer closed while reading header");
                return -1;
            }
            Err(e) => {
                set_last_error(format!("transport framed_recv: header read failed: {e}"));
                return -1;
            }
            Ok(n) => read_count += n,
        }
    }
    let frame_len = u32::from_le_bytes(header) as usize;
    if frame_len > MAX_FRAME_SIZE {
        let _ = sock.shutdown(Shutdown::Both);
        set_last_error(format!(
            "transport framed_recv: frame exceeds max size ({frame_len} > {MAX_FRAME_SIZE})"
        ));
        return -1;
    }
    if frame_len > buf.len() {
        let _ = sock.shutdown(Shutdown::Both);
        set_last_error(format!(
            "transport framed_recv: frame too large ({frame_len} > {}), closing connection",
            buf.len()
        ));
        return -1;
    }
    // Read payload.
    read_count = 0;
    while read_count < frame_len {
        if let Err(error) = attempt_socket_timeout(sock, true) {
            set_last_error(format!("transport authentication: {error}"));
            return -1;
        }
        match (&*sock).read(&mut buf[read_count..frame_len]) {
            Ok(0) => {
                set_last_error("transport framed_recv: peer closed while reading payload");
                return -1;
            }
            Err(e) => {
                set_last_error(format!("transport framed_recv: payload read failed: {e}"));
                return -1;
            }
            Ok(n) => read_count += n,
        }
    }
    #[expect(clippy::cast_possible_truncation, reason = "frame_len fits in c_int")]
    #[expect(clippy::cast_possible_wrap, reason = "C ABI: value fits in i32")]
    {
        frame_len as c_int
    }
}

fn accept_with_optional_timeout(listen_sock: &Socket, timeout_ms: c_int) -> Option<(Socket, bool)> {
    if timeout_ms >= 0 {
        let _ = listen_sock.set_nonblocking(true);
        #[expect(clippy::cast_sign_loss, reason = "guarded by >= 0")]
        let dur = std::time::Duration::from_millis(timeout_ms as u64);
        let start = std::time::Instant::now();
        loop {
            match listen_sock.accept() {
                Ok((conn, _)) => {
                    let _ = listen_sock.set_nonblocking(false);
                    return Some((conn, true));
                }
                Err(ref e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                    if start.elapsed() >= dur {
                        let _ = listen_sock.set_nonblocking(false);
                        return None;
                    }
                    std::thread::sleep(std::time::Duration::from_millis(1));
                }
                Err(_) => {
                    let _ = listen_sock.set_nonblocking(false);
                    return None;
                }
            }
        }
    }
    listen_sock.accept().ok().map(|(conn, _)| (conn, false))
}

// ---- TCP vtable callbacks --------------------------------------------------

unsafe extern "C" fn tcp_connect(impl_ptr: *mut c_void, address: *const c_char) -> c_int {
    cabi_guard!(impl_ptr.is_null() || address.is_null(), HEW_CONN_INVALID);
    // SAFETY: caller guarantees address is a valid C string.
    let Ok(addr_str) = unsafe { CStr::from_ptr(address) }.to_str() else {
        return HEW_CONN_INVALID;
    };
    let Some(sock_addr) = parse_host_port(addr_str) else {
        return HEW_CONN_INVALID;
    };

    let Ok(socket) = Socket::new(Domain::IPV4, Type::STREAM, Some(Protocol::TCP)) else {
        return HEW_CONN_INVALID;
    };
    let connected = match connection_attempt_remaining() {
        Some(remaining) if remaining.is_zero() => return HEW_CONN_INVALID,
        Some(remaining) => socket.connect_timeout(&SockAddr::from(sock_addr), remaining),
        None => socket.connect(&SockAddr::from(sock_addr)),
    };
    if connected.is_err() {
        return HEW_CONN_INVALID;
    }
    let _ = socket.set_tcp_nodelay(true);

    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &*impl_ptr.cast::<TcpTransport>() };
    tcp.slots.store_conn(socket)
}

unsafe extern "C" fn tcp_listen(impl_ptr: *mut c_void, address: *const c_char) -> c_int {
    cabi_guard!(impl_ptr.is_null() || address.is_null(), -1);
    // SAFETY: caller guarantees address is a valid C string.
    let Ok(addr_str) = unsafe { CStr::from_ptr(address) }.to_str() else {
        return -1;
    };
    let Some(sock_addr) = parse_host_port(addr_str) else {
        return -1;
    };

    let Ok(socket) = Socket::new(Domain::IPV4, Type::STREAM, Some(Protocol::TCP)) else {
        return -1;
    };
    let _ = socket.set_reuse_address(true);
    if socket.bind(&SockAddr::from(sock_addr)).is_err() {
        return -1;
    }
    if socket.listen(128).is_err() {
        return -1;
    }

    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &mut *impl_ptr.cast::<TcpTransport>() };
    tcp.listen_sock = Some(socket);
    0
}

unsafe extern "C" fn tcp_accept(impl_ptr: *mut c_void, timeout_ms: c_int) -> c_int {
    cabi_guard!(impl_ptr.is_null(), HEW_CONN_INVALID);
    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &*impl_ptr.cast::<TcpTransport>() };
    let Some(listen_sock) = &tcp.listen_sock else {
        return HEW_CONN_INVALID;
    };

    let Some((conn, used_timeout)) = accept_with_optional_timeout(listen_sock, timeout_ms) else {
        return HEW_CONN_INVALID;
    };
    let _ = conn.set_tcp_nodelay(true);
    if used_timeout {
        let _ = conn.set_nonblocking(false);
    }
    tcp.slots.store_conn(conn)
}

unsafe extern "C" fn tcp_send(
    impl_ptr: *mut c_void,
    conn: c_int,
    data: *const c_void,
    len: usize,
) -> c_int {
    cabi_guard!(
        impl_ptr.is_null() || data.is_null() || len > isize::MAX as usize,
        -1
    );
    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &*impl_ptr.cast::<TcpTransport>() };
    let sock = match tcp.slots.get_conn(conn) {
        Ok(Some(sock)) => sock,
        Ok(None) | Err(ConnLookupError::Poisoned { .. }) => return -1,
    };
    let slice = if len == 0 {
        &[]
    } else {
        // SAFETY: data is valid for `len` bytes per caller contract.
        unsafe { std::slice::from_raw_parts(data.cast::<u8>(), len) }
    };
    let previous = sock.write_timeout().ok().flatten();
    let result = framed_send(&sock, slice);
    if connection_attempt_remaining().is_some() {
        let _ = sock.set_write_timeout(previous);
    }
    result
}

unsafe extern "C" fn tcp_recv(
    impl_ptr: *mut c_void,
    conn: c_int,
    buf: *mut c_void,
    buf_size: usize,
) -> c_int {
    cabi_guard!(
        impl_ptr.is_null() || buf.is_null() || buf_size > isize::MAX as usize,
        -1
    );
    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &*impl_ptr.cast::<TcpTransport>() };
    let sock = match tcp.slots.get_conn(conn) {
        Ok(Some(sock)) => sock,
        Ok(None) | Err(ConnLookupError::Poisoned { .. }) => return -1,
    };
    let slice = if buf_size == 0 {
        &mut []
    } else {
        // SAFETY: buf is valid for buf_size bytes per caller contract.
        unsafe { std::slice::from_raw_parts_mut(buf.cast::<u8>(), buf_size) }
    };
    let previous = sock.read_timeout().ok().flatten();
    let result = framed_recv(&sock, slice);
    if connection_attempt_remaining().is_some() {
        let _ = sock.set_read_timeout(previous);
    }
    result
}

unsafe extern "C" fn tcp_close_conn(impl_ptr: *mut c_void, conn: c_int) {
    cabi_guard!(impl_ptr.is_null());
    // SAFETY: impl_ptr points to a valid TcpTransport.
    let tcp = unsafe { &*impl_ptr.cast::<TcpTransport>() };
    tcp.slots.remove_conn(conn);
}

unsafe extern "C" fn tcp_destroy(impl_ptr: *mut c_void) {
    cabi_guard!(impl_ptr.is_null());
    // SAFETY: impl_ptr was created by Box::into_raw in hew_transport_tcp_new.
    let _ = unsafe { Box::from_raw(impl_ptr.cast::<TcpTransport>()) }; // ALLOCATOR-PAIRING: GlobalAlloc
}

static TCP_OPS: HewTransportOps = HewTransportOps {
    connect: Some(tcp_connect),
    listen: Some(tcp_listen),
    accept: Some(tcp_accept),
    send: Some(tcp_send),
    recv: Some(tcp_recv),
    close_conn: Some(tcp_close_conn),
    destroy: Some(tcp_destroy),
};

/// Whether `transport` is the native TCP transport, by ops identity.
///
/// # Safety
/// `transport` is null or valid for the duration of the call.
pub(crate) unsafe fn hew_transport_is_tcp(transport: *const HewTransport) -> bool {
    if transport.is_null() {
        return false;
    }
    // SAFETY: caller guarantees `transport` is valid for the duration of this helper.
    std::ptr::eq(unsafe { &*transport }.ops, &raw const TCP_OPS)
}

/// The port a TCP transport's listener is bound to, or `None` for another
/// transport or before it listens.
///
/// # Safety
/// `transport` is null or valid for the duration of the call.
pub(crate) unsafe fn hew_transport_tcp_bound_port(transport: *mut HewTransport) -> Option<u16> {
    if transport.is_null() {
        return None;
    }
    // SAFETY: caller guarantees `transport` is valid for the duration of this helper.
    let transport = unsafe { &*transport };
    if !std::ptr::eq(transport.ops, &raw const TCP_OPS) || transport.r#impl.is_null() {
        return None;
    }
    // SAFETY: the TCP ops check above guarantees the impl pointer is a TcpTransport.
    let tcp = unsafe { &*transport.r#impl.cast::<TcpTransport>() };
    tcp.listen_sock
        .as_ref()?
        .local_addr()
        .ok()?
        .as_socket()
        .map(|addr| addr.port())
}

/// Wake every thread blocked on one of this transport's connections, including
/// an admission that has not been handed to a connection manager yet. Slots stay
/// allocated until their owners close them. Node stop calls this so a stalled
/// peer cannot hold teardown. TCP, Unix and `quic_mesh` transports are swept.
///
/// # Safety
/// `transport` is null or valid for the duration of the call.
pub(crate) unsafe fn hew_transport_cancel_io(transport: *mut HewTransport) {
    if transport.is_null() {
        return;
    }
    // SAFETY: caller guarantees `transport` is valid for the duration of this call.
    let transport = unsafe { &*transport };
    if transport.r#impl.is_null() {
        return;
    }
    if std::ptr::eq(transport.ops, &raw const TCP_OPS) {
        // SAFETY: the TCP ops check guarantees the impl pointer is a TcpTransport.
        unsafe { &*transport.r#impl.cast::<TcpTransport>() }
            .slots
            .cancel_all();
    } else {
        // Whichever of these is compiled in recognises its own transport; on
        // a build with neither, only TCP transports exist.
        #[cfg(unix)]
        unix_transport::cancel_io(transport);
        #[cfg(feature = "quic")]
        crate::quic_mesh::cancel_io(transport);
    }
}

/// A connection's remote socket address, dispatched by ops identity
/// (mirroring `hew_transport_is_quic_mesh`), never a vtable change:
/// - TCP ops ⇒ the stored socket's `peer_addr()`.
/// - quic-mesh ops ⇒ the live `PeerConn::remote_address()`.
/// - any other / stub / null ⇒ `None`.
///
/// # Safety
///
/// `transport` must be null or a valid pointer for the duration of this call.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn hew_transport_conn_remote_addr(
    transport: *mut HewTransport,
    conn_id: c_int,
) -> Option<SocketAddr> {
    if transport.is_null() {
        return None;
    }
    // SAFETY: caller guarantees `transport` is valid for this call.
    let t = unsafe { &*transport };
    if std::ptr::eq(t.ops, &raw const TCP_OPS) && !t.r#impl.is_null() {
        // SAFETY: the TCP ops check guarantees the impl pointer is a TcpTransport.
        let tcp = unsafe { &*t.r#impl.cast::<TcpTransport>() };
        return tcp.slots.peer_addr(conn_id);
    }
    #[cfg(feature = "quic")]
    {
        // SAFETY: `transport` is valid per the caller contract.
        if unsafe { crate::quic_mesh::hew_transport_is_quic_mesh(transport) } {
            // SAFETY: the mesh ops check inside the accessor guards the impl cast.
            return unsafe {
                crate::quic_mesh::hew_quic_mesh_transport_conn_remote_addr(transport, conn_id)
            };
        }
    }
    None
}

/// Classify a connection's remote endpoint for per-connection posture
/// selection (issue #2652). A connection whose address is unavailable is
/// [`RemoteIpClass::Unknown`](crate::peer_binding::RemoteIpClass::Unknown),
/// which the admission path treats as strict, fail-closed.
///
/// # Safety
///
/// `transport` must be null or a valid pointer for the duration of this call.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn hew_transport_conn_remote_ip_class(
    transport: *mut HewTransport,
    conn_id: c_int,
) -> crate::peer_binding::RemoteIpClass {
    // SAFETY: forwarded caller contract.
    unsafe { hew_transport_conn_remote_addr(transport, conn_id) }.map_or(
        crate::peer_binding::RemoteIpClass::Unknown,
        classify_remote_socket_addr,
    )
}

/// Classify a resolved socket address as loopback vs routable.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn classify_remote_socket_addr(addr: SocketAddr) -> crate::peer_binding::RemoteIpClass {
    if addr.ip().is_loopback() {
        crate::peer_binding::RemoteIpClass::Loopback
    } else {
        crate::peer_binding::RemoteIpClass::NonLoopback
    }
}

/// Create a new TCP transport.
///
/// # Safety
///
/// The returned pointer must be freed by calling the transport's `destroy` op.
#[no_mangle]
pub unsafe extern "C" fn hew_transport_tcp_new() -> *mut HewTransport {
    let tcp = Box::new(TcpTransport::new());
    let transport = Box::new(HewTransport {
        ops: &raw const TCP_OPS,
        r#impl: Box::into_raw(tcp).cast::<c_void>(), // ALLOCATOR-PAIRING: GlobalAlloc
    });
    Box::into_raw(transport) // ALLOCATOR-PAIRING: GlobalAlloc
}

// ===========================================================================
// Simple TCP API for Hew stdlib (`std::net`)
// ===========================================================================

// TCP sockets live in reactor slots: the slot table is the one handle table,
// and a slot owns its socket, so operations never duplicate a descriptor to
// reach it.

fn tcp_slot(handle: c_int) -> Option<Arc<Slot>> {
    crate::reactor::lookup(handle)
}

/// Transfer a newly connected socket to the native handle table. The caller
/// owns the returned handle and must close it if result delivery loses a race.
pub(crate) fn tcp_adopt_connection(stream: TcpStream) -> c_int {
    let _ = stream.set_nodelay(true);
    tcp_counters().connect_count.fetch_add(1, Ordering::Relaxed);
    tcp_register_owned_stream(stream)
}

/// Register an already-connected stream owner, including a cloned stream half.
/// Splitting ownership does not report another network connection event.
pub(crate) fn tcp_register_owned_stream(stream: TcpStream) -> c_int {
    crate::reactor::register(IoObject::TcpStream(stream))
}

/// Return the bound local port of a stdlib TCP listener handle, or `None` if
/// the handle is unknown. Useful when binding to port 0 (ephemeral) and
/// needing the OS-assigned port.
#[must_use]
pub fn tcp_listener_local_port(handle: c_int) -> Option<u16> {
    tcp_slot(handle)?
        .listener()?
        .local_addr()
        .ok()
        .map(|address| address.port())
}

#[no_mangle]
pub extern "C" fn hew_tcp_listener_local_port(listener: c_int) -> c_int {
    tcp_listener_local_port(listener).map_or(-1, c_int::from)
}

/// Outcome of a stream-clone attempt for the TCP bridge.
///
/// Distinguishes "no such connection handle" (a genuine EBADF) from "the
/// handle is live but `try_clone`/`dup(2)` failed" (e.g. EMFILE/ENFILE under fd
/// pressure), so `hew_tcp_stream_from_conn` can report the real errno instead
/// of mislabeling a resource-exhaustion failure as an invalid handle.
pub(crate) enum CloneOutcome {
    /// The handle was live and the clone succeeded.
    Cloned(TcpStream),
    /// No connection with this handle is registered (genuine EBADF).
    NoEntry,
    /// The handle was live but the clone/dup failed with this OS error.
    Failed(std::io::Error),
}

pub(crate) fn tcp_clone_stream(handle: c_int) -> Option<TcpStream> {
    match tcp_clone_stream_outcome(handle) {
        CloneOutcome::Cloned(stream) => Some(stream),
        CloneOutcome::NoEntry | CloneOutcome::Failed(_) => None,
    }
}

/// Clone a connection's socket, distinguishing "no such handle" from "handle
/// live but clone failed" so the stream bridge can report the real errno.
pub(crate) fn tcp_clone_stream_outcome(handle: c_int) -> CloneOutcome {
    let Some(slot) = tcp_slot(handle) else {
        return CloneOutcome::NoEntry;
    };
    let Some(stream) = slot.stream() else {
        return CloneOutcome::NoEntry;
    };
    // Deterministic test-only injection: with a live table entry confirmed,
    // fail this clone if the current thread armed it (the valid-handle-
    // clone-failed path). Production builds never compile this branch.
    #[cfg(any(test, feature = "clone-failure-test"))]
    if clone_failure_hook::take_should_fail() {
        return CloneOutcome::Failed(std::io::Error::from_raw_os_error(
            clone_failure_hook::INJECTED_CLONE_ERRNO,
        ));
    }
    match stream.try_clone() {
        Ok(clone) => CloneOutcome::Cloned(clone),
        Err(err) => CloneOutcome::Failed(err),
    }
}

/// Deterministic clone-failure injection seam for the consumed-connection
/// ownership tests (#2650). See the `clone-failure-test` feature.
#[cfg(any(test, feature = "clone-failure-test"))]
pub(crate) mod clone_failure_hook {
    use std::cell::RefCell;
    use std::collections::VecDeque;

    /// OS errno the injected clone failure reports. `EMFILE` ("too many open
    /// files") is the realistic `dup(2)` failure the bridge must surface, and
    /// is deliberately distinct from `EBADF` (9, the genuine-invalid-handle
    /// code) so the diagnostic test can prove the two are no longer conflated.
    pub const INJECTED_CLONE_ERRNO: i32 = libc::EMFILE;

    thread_local! {
        /// Pending forced-failure decisions for upcoming `tcp_clone_stream`
        /// calls on this thread, in call order. `true` = fail the clone.
        static FORCE: RefCell<VecDeque<bool>> = const { RefCell::new(VecDeque::new()) };
    }

    /// Test-only: arm deterministic failure of the next one/two
    /// `tcp_clone_stream` calls on the CURRENT thread. `first` decides clone #1
    /// (the read fd), `second` decides clone #2 (the write fd). Replaces any
    /// previously-armed decisions.
    pub fn force_next_clone_failures(first: bool, second: bool) {
        FORCE.with(|f| {
            let mut q = f.borrow_mut();
            q.clear();
            q.push_back(first);
            q.push_back(second);
        });
    }

    /// Clear any armed decisions on the current thread.
    pub fn clear_clone_failures() {
        FORCE.with(|f| f.borrow_mut().clear());
    }

    /// Consume the next armed decision (unarmed ⇒ `false`/succeed). Called by
    /// `tcp_clone_stream` only after a live table entry is confirmed.
    pub(crate) fn take_should_fail() -> bool {
        FORCE.with(|f| f.borrow_mut().pop_front().unwrap_or(false))
    }
}

#[cfg(any(test, feature = "clone-failure-test"))]
pub use clone_failure_hook::{
    clear_clone_failures, force_next_clone_failures, INJECTED_CLONE_ERRNO,
};

/// Remove a TCP connection handle from the table WITHOUT calling `shutdown`.
///
/// Used by `hew_tcp_stream_from_conn` after cloning the socket for the read
/// and write backings. The clones share the socket, so `shutdown` here would
/// end them too; this only releases the handle's own descriptor.
pub(crate) fn tcp_release_conn(handle: c_int) {
    drop(crate::reactor::unregister(handle));
}

/// Close a connection whose user-facing handle has no remaining owner:
/// remove its slot, shut the socket down, and let the slot's last reference
/// close the descriptor. Returns whether `handle` named a live connection.
fn tcp_close_unowned_conn(handle: c_int) -> bool {
    if tcp_slot(handle)
        .and_then(|slot| slot.stream().map(|_| ()))
        .is_none()
    {
        return false;
    }
    let Some(slot) = crate::reactor::unregister(handle) else {
        return false;
    };
    if let Some(stream) = slot.stream() {
        let _ = stream.shutdown(Shutdown::Both);
    }
    true
}

/// Close a freshly accepted connection handle that no Hew owner took: the
/// accept completed after its operation was cancelled or freed.
pub(crate) fn tcp_close_orphan_conn(handle: c_int) {
    let _ = tcp_close_unowned_conn(handle);
}

/// Test-only: create a connected loopback TCP socketpair, register the server
/// end as a conn handle, and return `(conn_handle, client_stream)`. The caller
/// closes `conn_handle` with [`tcp_close_raw_for_test`] and drops
/// `client_stream`.
#[cfg(test)]
pub(crate) fn tcp_socketpair_conn_for_test() -> (c_int, TcpStream) {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
    let addr = listener.local_addr().expect("listener addr");
    let client = TcpStream::connect(addr).expect("connect loopback client");
    let (server, _) = listener.accept().expect("accept loopback server");
    server.set_nodelay(true).ok();
    (tcp_register_owned_stream(server), client)
}

/// Test-only: remove a conn handle's stream from the table (no shutdown), the
/// counterpart to [`tcp_socketpair_conn_for_test`].
#[cfg(test)]
pub(crate) fn tcp_close_raw_for_test(handle: c_int) {
    tcp_release_conn(handle);
}

/// Test-only: bind a loopback listener, register it as a listener handle, and
/// connect a client so exactly one connection is pending in the kernel accept
/// queue. Returns `(listener_handle, client_stream)`.
#[cfg(test)]
pub(crate) fn tcp_listener_with_pending_conn_for_test() -> (c_int, TcpStream) {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
    let addr = listener.local_addr().expect("listener addr");
    let handle = crate::reactor::register(IoObject::TcpListener(listener));
    let client = TcpStream::connect(addr).expect("connect loopback client");
    (handle, client)
}

/// Test-only: check whether a specific connection handle is currently live.
#[cfg(any(test, feature = "clone-failure-test"))]
#[must_use]
pub fn tcp_streams_has_handle_for_test(handle: c_int) -> bool {
    tcp_slot(handle).is_some_and(|slot| slot.stream().is_some())
}

/// Record that shutdown refused a new connection or listener.
fn refuse_for_shutdown(operation: &str) {
    hew_cabi::sink::set_last_error_with_errno(
        crate::shutdown::refusal_message(operation),
        crate::stream_error::CANCELLED_ERRNO,
    );
}

/// Open a TCP listener at `addr` (`host:port`).
///
/// Returns a positive listener handle, or -1 on error.
///
/// # Safety
///
/// `addr` must be a valid, NUL-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_listen(addr: *const c_char) -> c_int {
    cabi_guard!(addr.is_null(), -1);
    // SAFETY: caller guarantees `addr` is a valid C string.
    let Ok(addr_str) = unsafe { CStr::from_ptr(addr) }.to_str() else {
        return -1;
    };
    // Allow ":port" shorthand — Rust's ToSocketAddrs doesn't resolve empty host.
    let owned;
    let bind_addr = if addr_str.starts_with(':') {
        owned = format!("0.0.0.0{addr_str}");
        owned.as_str()
    } else {
        addr_str
    };
    if crate::shutdown::refuses_new_root_work() {
        refuse_for_shutdown("hew_tcp_listen");
        return -1;
    }
    let listener = match TcpListener::bind(bind_addr) {
        Ok(l) => l,
        Err(e) => {
            hew_cabi::sink::set_last_error_with_errno(
                format!("hew_tcp_listen: {e}"),
                e.raw_os_error().unwrap_or(0),
            );
            return -1;
        }
    };
    crate::reactor::register(IoObject::TcpListener(listener))
}

/// Accept one incoming TCP connection from a listener handle.
///
/// Returns a positive connection handle, or -1 on error.
#[no_mangle]
pub extern "C" fn hew_tcp_accept(listener: c_int) -> c_int {
    let _ = crate::stream_error::take_last_error();
    if crate::reactor::listener_admission_closed() {
        refuse_for_shutdown("hew_tcp_accept");
        return -1;
    }
    let Some(slot) = tcp_slot(listener) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_accept: invalid listener".into(),
            libc::EBADF,
        );
        return -1;
    };
    let Some(listener) = slot.listener() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_accept: handle is not a listener".into(),
            libc::EBADF,
        );
        return -1;
    };
    let (stream, _) = match listener.accept() {
        Ok(accepted) => accepted,
        Err(e) => {
            record_tcp_error_kind(e.kind());
            hew_cabi::sink::set_last_error_with_errno(
                format!("hew_tcp_accept: {e}"),
                e.raw_os_error().unwrap_or(0),
            );
            return -1;
        }
    };
    let _ = stream.set_nodelay(true);
    count_accept();
    tcp_register_owned_stream(stream)
}

/// Resolve `target` (`host:port`) with the system resolver. `None` on a
/// resolver error.
fn resolve_addr(target: &str) -> Option<Vec<SocketAddr>> {
    target
        .to_socket_addrs()
        .map(Iterator::collect::<Vec<_>>)
        .ok()
}

/// Connect to a TCP endpoint at `addr` (`host:port`).
///
/// Returns a positive connection handle, or -1 on error.
///
/// # Safety
///
/// `addr` must be a valid, NUL-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_connect(addr: *const c_char) -> c_int {
    // SAFETY: forwarded contract; deadline_ms=0 disables the deadline.
    unsafe { hew_tcp_connect_timed(addr, 0) }
}

/// Connect to a TCP endpoint at `addr` (`host:port`), blocking the calling
/// thread. Hew code connects through `hew_async_tcp_connect` instead.
///
/// `deadline_ms <= 0` disables the deadline (no time limit). Otherwise the
/// handshake gets what remains of `deadline_ms` after `getaddrinfo`, which
/// itself is not bounded. On expiry returns -1 with errno=ETIMEDOUT.
///
/// # Safety
///
/// `addr` must be a valid, NUL-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_connect_timed(addr: *const c_char, deadline_ms: i64) -> c_int {
    cabi_guard!(addr.is_null(), -1);
    // SAFETY: caller guarantees `addr` is a valid C string.
    let Ok(addr_str) = unsafe { CStr::from_ptr(addr) }.to_str() else {
        return -1;
    };
    // Allow ":port" shorthand — connect to localhost.
    let owned;
    let connect_addr: &str = if addr_str.starts_with(':') {
        owned = format!("127.0.0.1{addr_str}");
        owned.as_str()
    } else {
        addr_str
    };

    if crate::shutdown::refuses_new_root_work() {
        refuse_for_shutdown("hew_tcp_connect");
        return -1;
    }
    let start = std::time::Instant::now();
    let Some(addrs) = resolve_addr(connect_addr) else {
        hew_cabi::sink::set_last_error_with_errno(
            String::from("hew_tcp_connect: DNS resolution failed"),
            0,
        );
        return -1;
    };
    let Some(sock_addr) = addrs.into_iter().next() else {
        hew_cabi::sink::set_last_error_with_errno(
            String::from("hew_tcp_connect: no addresses resolved"),
            0,
        );
        return -1;
    };

    let stream = if deadline_ms <= 0 {
        match TcpStream::connect(sock_addr) {
            Ok(s) => s,
            Err(e) => {
                record_tcp_error_kind(e.kind());
                hew_cabi::sink::set_last_error_with_errno(
                    format!("hew_tcp_connect: {e}"),
                    e.raw_os_error().unwrap_or(0),
                );
                return -1;
            }
        }
    } else {
        // Single budget: residual = total - DNS time spent.
        #[expect(clippy::cast_sign_loss, reason = "deadline_ms > 0 checked above")]
        let total = std::time::Duration::from_millis(deadline_ms as u64);
        let Some(remaining) = total.checked_sub(start.elapsed()) else {
            tcp_counters().error_count.fetch_add(1, Ordering::Relaxed);
            hew_cabi::sink::set_last_error_with_errno(
                format!("hew_tcp_connect: deadline exhausted in DNS phase ({deadline_ms} ms)"),
                etimedout_errno(),
            );
            return -1;
        };
        match TcpStream::connect_timeout(&sock_addr, remaining) {
            Ok(s) => s,
            Err(e) => {
                record_tcp_error_kind(e.kind());
                hew_cabi::sink::set_last_error_with_errno(
                    format!("hew_tcp_connect: {e}"),
                    e.raw_os_error().unwrap_or(0),
                );
                return -1;
            }
        }
    };
    tcp_adopt_connection(stream)
}

/// The errno a socket deadline reports: `WSAETIMEDOUT` on Windows, where the
/// C runtime's `ETIMEDOUT` is not a socket error, and `ETIMEDOUT` elsewhere.
pub(crate) const fn etimedout_errno() -> i32 {
    #[cfg(windows)]
    {
        10060
    }
    #[cfg(not(windows))]
    {
        libc::ETIMEDOUT
    }
}

/// Set read timeout on a TCP connection handle.
///
/// `timeout_ms < 0` clears the timeout.
/// Returns 0 on success, -1 on error.
#[no_mangle]
pub extern "C" fn hew_tcp_set_read_timeout(fd: c_int, timeout_ms: c_int) -> c_int {
    let Some(slot) = tcp_slot(fd) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_set_read_timeout: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let Some(stream) = slot.stream() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_set_read_timeout: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let timeout = if timeout_ms < 0 {
        None
    } else {
        let Ok(timeout_ms) = u64::try_from(timeout_ms) else {
            hew_cabi::sink::set_last_error_with_errno(
                "hew_tcp_set_read_timeout: invalid timeout value".into(),
                22, // EINVAL: Invalid argument
            );
            return -1;
        };
        Some(std::time::Duration::from_millis(timeout_ms))
    };
    if let Err(e) = stream.set_read_timeout(timeout) {
        hew_cabi::sink::set_last_error_with_errno(
            format!("hew_tcp_set_read_timeout: {e}"),
            e.raw_os_error().unwrap_or(0),
        );
        return -1;
    }
    0
}

/// Set write timeout on a TCP connection handle.
///
/// `timeout_ms < 0` clears the timeout.
/// Returns 0 on success, -1 on error.
#[no_mangle]
pub extern "C" fn hew_tcp_set_write_timeout(fd: c_int, timeout_ms: c_int) -> c_int {
    let Some(slot) = tcp_slot(fd) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_set_write_timeout: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let Some(stream) = slot.stream() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_set_write_timeout: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let timeout = if timeout_ms < 0 {
        None
    } else {
        let Ok(timeout_ms) = u64::try_from(timeout_ms) else {
            hew_cabi::sink::set_last_error_with_errno(
                "hew_tcp_set_write_timeout: invalid timeout value".into(),
                22, // EINVAL: Invalid argument
            );
            return -1;
        };
        Some(std::time::Duration::from_millis(timeout_ms))
    };
    if let Err(e) = stream.set_write_timeout(timeout) {
        hew_cabi::sink::set_last_error_with_errno(
            format!("hew_tcp_set_write_timeout: {e}"),
            e.raw_os_error().unwrap_or(0),
        );
        return -1;
    }
    0
}

/// Connect to a TCP endpoint with a timeout, blocking the calling thread.
/// The handshake gets what remains of the timeout after `getaddrinfo`.
///
/// Returns a positive connection handle, or -1 on error.
///
/// # Safety
///
/// `host` must be a valid, NUL-terminated C string.
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_connect_timeout(
    host: *const c_char,
    port: c_int,
    timeout_ms: c_int,
) -> c_int {
    if host.is_null() || timeout_ms < 0 {
        return -1;
    }
    let Ok(port) = u16::try_from(port) else {
        return -1;
    };
    let Ok(timeout_ms_u64) = u64::try_from(timeout_ms) else {
        return -1;
    };
    // SAFETY: caller guarantees `host` is a valid C string.
    let Ok(host_str) = unsafe { CStr::from_ptr(host) }.to_str() else {
        return -1;
    };

    if crate::shutdown::refuses_new_root_work() {
        refuse_for_shutdown("hew_tcp_connect_timeout");
        return -1;
    }
    let target = format!("{host_str}:{port}");
    let start = std::time::Instant::now();
    let total = std::time::Duration::from_millis(timeout_ms_u64);
    let Some(addrs) = resolve_addr(&target) else {
        return -1;
    };
    let Some(sock_addr) = addrs.into_iter().next() else {
        return -1;
    };
    // Cleanup-all-exits: residual budget is enforced even if DNS used most
    // of the deadline; on exhaustion we set ETIMEDOUT and bail without
    // opening a socket.
    let Some(remaining) = total.checked_sub(start.elapsed()) else {
        tcp_counters().error_count.fetch_add(1, Ordering::Relaxed);
        hew_cabi::sink::set_last_error_with_errno(
            format!("hew_tcp_connect_timeout: deadline exhausted in DNS phase ({timeout_ms} ms)"),
            etimedout_errno(),
        );
        return -1;
    };
    let Ok(stream) = TcpStream::connect_timeout(&sock_addr, remaining) else {
        return -1;
    };
    let _ = stream.set_nodelay(true);
    tcp_register_owned_stream(stream)
}

/// Read up to 8192 bytes from a TCP connection into a fresh `bytes` value.
///
/// Returns a by-value [`crate::bytes::BytesTriple`] — the canonical `bytes`
/// representation codegen materialises for a `bytes`-typed return (a 16-byte
/// `{ptr, offset, len}` struct passed in `rax:rdx`). The triple OWNS a freshly
/// allocated, refcount-1 buffer holding exactly the bytes read (mirrors
/// `hew_bytes_from_static`'s construction + ownership). On EOF or error an
/// empty triple (`null` ptr, len 0) is returned. The two are distinguished by
/// the paired error state, not by the returned value: an orderly EOF clears
/// it, a read failure records the OS errno, and an invalid handle records
/// `EBADF`. `net.Connection.try_read` consumes that state immediately after
/// this call. The Hew drop spine releases the buffer via `hew_bytes_drop`.
#[no_mangle]
pub extern "C" fn hew_tcp_read(conn: c_int) -> crate::bytes::BytesTriple {
    let empty = crate::bytes::BytesTriple {
        ptr: std::ptr::null_mut(),
        offset: 0,
        len: 0,
    };
    let Some(slot) = tcp_slot(conn) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_read: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return empty;
    };
    let Some(mut stream) = slot.stream() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_read: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return empty;
    };
    let mut buf = [0u8; 8192];
    match stream.read(&mut buf) {
        // An orderly EOF is a valid empty read, so the paired error state is
        // cleared: a stale errno from an earlier operation must never be read
        // back as this read's failure.
        Ok(0) => {
            clear_tcp_error_state();
            empty
        }
        Err(e) => {
            record_tcp_error_kind(e.kind());
            hew_cabi::sink::set_last_error_with_errno(
                format!("hew_tcp_read: {e}"),
                e.raw_os_error().unwrap_or(0),
            );
            empty
        }
        Ok(n) => {
            clear_tcp_error_state();
            tcp_counters()
                .bytes_read
                .fetch_add(n as u64, Ordering::Relaxed);
            #[expect(
                clippy::cast_possible_truncation,
                reason = "TCP reads are bounded by the 8192-byte stack buffer"
            )]
            let len = n as u32;
            // SAFETY: `buf` is valid for `len` bytes; `hew_bytes_from_static`
            // copies them into a fresh, refcount-1 bytes allocation the caller
            // owns (identical construction/ownership to `hew_bytes_from_str`).
            unsafe { crate::bytes::hew_bytes_from_static(buf.as_ptr(), len) }
        }
    }
}

/// Discard any error message and errno left in the shared thread-local.
///
/// Both getters clear as they read, so reading them is the clear.
fn clear_tcp_error_state() {
    let _ = hew_cabi::sink::hew_stream_last_errno();
    let ptr = hew_cabi::sink::hew_stream_last_error();
    if !ptr.is_null() {
        // SAFETY: `ptr` is the fresh managed string the getter handed us;
        // it must be released through the matching managed release path.
        unsafe { hew_cabi::string::string_release(ptr) };
    }
}

/// Write a `bytes` value to a TCP connection.
///
/// Takes a POINTER to the caller's [`crate::bytes::BytesTriple`] (the address of
/// the `bytes` value's stack slot). The active region
/// `data.ptr[data.offset .. data.offset + data.len]` is written verbatim; no
/// newline is appended. The buffer is BORROWED for the duration of the call —
/// ownership stays with the caller, whose drop spine releases it via
/// `hew_bytes_drop`.
///
/// By-pointer (not by-value): a 16-byte triple passed by value as a non-first
/// argument loses its offset/len eightbyte at the current codegen C-ABI
/// boundary; passing the address is ABI-portable (mirrors `hew_bytes_push`).
/// Codegen passes the triple alloca's address for the `data: bytes` parameter
/// (the uniform by-pointer bytes-param convention).
///
/// Returns number of bytes written, or -1 on error.
///
/// # Safety
///
/// `data` must point to a valid `BytesTriple` (non-null pointer to the caller's
/// triple slot): either its `ptr` is null with `len == 0`, or `ptr` points to a
/// `hew_bytes_*` allocation whose active region `[offset, offset + len)` is in
/// bounds.
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_write(
    conn: c_int,
    data: *const crate::bytes::BytesTriple,
) -> c_int {
    if data.is_null() {
        return -1;
    }
    // SAFETY: `data` points to the caller's valid BytesTriple slot.
    let data = unsafe { &*data };
    let len = data.len;
    if len == 0 || data.ptr.is_null() {
        // Empty write: nothing to send, succeeds with 0 bytes (matches the
        // previous empty-HewVec behaviour). A null ptr only ever pairs with
        // len 0 in a valid triple.
        return 0;
    }
    let Some(slot) = tcp_slot(conn) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_write: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let Some(mut stream) = slot.stream() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_write: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    // SAFETY: `data.ptr + data.offset` is valid for `data.len` bytes per the
    // BytesTriple contract; we only read (no mutation, no free).
    let payload =
        unsafe { std::slice::from_raw_parts(data.ptr.add(data.offset as usize), len as usize) };
    let mut committed = 0usize;
    while committed < payload.len() {
        match stream.write(&payload[committed..]) {
            Ok(0) => {
                crate::stream_error::set_last_error_with_errno_and_kind(
                    "hew_tcp_write: socket accepted no bytes".into(),
                    libc::EIO,
                    crate::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
                );
                return -1;
            }
            Ok(count) => committed += count,
            Err(e) if e.kind() == ErrorKind::Interrupted => {}
            Err(e) => {
                record_tcp_error_kind(e.kind());
                // A write timeout (`SO_SNDTIMEO`) surfaces as WouldBlock or
                // TimedOut once a prefix may already have reached the kernel:
                // the caller learns how much, and the stream position is
                // unknown to the peer, so the connection is retired rather
                // than retried.
                let kind = if matches!(e.kind(), ErrorKind::WouldBlock | ErrorKind::TimedOut) {
                    crate::stream_error::IO_ERROR_KIND_TIMED_OUT
                } else {
                    crate::stream_error::io_error_kind_tag(e.kind())
                };
                crate::stream_error::set_last_write_committed(
                    i64::try_from(committed).unwrap_or(i64::MAX),
                );
                crate::stream_error::set_last_error_with_errno_and_kind(
                    format!("hew_tcp_write: {e}"),
                    e.raw_os_error().unwrap_or(0),
                    kind,
                );
                return -1;
            }
        }
    }
    tcp_counters()
        .bytes_written
        .fetch_add(u64::from(len), Ordering::Relaxed);
    let Ok(written) = c_int::try_from(len) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_write: payload length exceeds c_int range".into(),
            22, // EINVAL: Invalid argument
        );
        return -1;
    };
    written
}

// W4.039 — the native Vec-backed `hew_bytes_to_string(*mut HewVec)` export
// was deleted when `Bytes -> String` conversion was canonicalised onto the
// `BytesTriple` ABI. The canonical entry point now lives in
// `hew-runtime/src/bytes.rs::hew_bytes_to_string` and consumes a single
// `#[repr(C)] BytesTriple` argument cross-target.

#[cfg(test)]
mod tests {
    use super::*;
    use crate::run_in_isolated_test_process;
    use std::ffi::CString;
    use std::io;
    use std::sync::{Mutex, PoisonError};

    /// A forked child that waits, as one between fork and exec does, holding
    /// a copy of every descriptor this process had open, until dropped.
    #[cfg(target_os = "linux")]
    struct ForkedChild(libc::pid_t);

    #[cfg(target_os = "linux")]
    impl ForkedChild {
        fn hold_descriptors() -> Self {
            // SAFETY: the child calls only async-signal-safe functions.
            let pid = unsafe { libc::fork() };
            assert!(pid >= 0, "fork: {}", io::Error::last_os_error());
            if pid == 0 {
                loop {
                    // SAFETY: pause is async-signal-safe; the parent kills the child.
                    unsafe { libc::pause() };
                }
            }
            Self(pid)
        }
    }

    #[cfg(target_os = "linux")]
    impl Drop for ForkedChild {
        fn drop(&mut self) {
            // SAFETY: the child is this process's own and is reaped once.
            unsafe {
                libc::kill(self.0, libc::SIGKILL);
                libc::waitpid(self.0, std::ptr::null_mut(), 0);
            }
        }
    }

    /// A child process between fork and exec holds a copy of the listener,
    /// so closing the program's own descriptor alone leaves the address bound.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_closed_listener_gives_its_address_back_while_a_child_holds_it() {
        let _guard = crate::runtime_test_guard();
        let bind = CString::new("127.0.0.1:0").unwrap();
        // SAFETY: `bind` is a live NUL-terminated string for this call.
        let listener = unsafe { hew_tcp_listen(bind.as_ptr()) };
        assert!(listener > 0);
        let address = CString::new(format!(
            "127.0.0.1:{}",
            hew_tcp_listener_local_port(listener)
        ))
        .unwrap();
        let child = ForkedChild::hold_descriptors();
        let closed = hew_tcp_listener_close(listener);
        // SAFETY: `address` is a live NUL-terminated string for this call.
        let again = unsafe { hew_tcp_listen(address.as_ptr()) };
        drop(child);
        assert_eq!(closed, 0);
        assert!(again > 0, "the closed listener's address should be free");
        assert_eq!(hew_tcp_listener_close(again), 0);
    }

    /// The node transport gives its address back the same way when destroyed.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_destroyed_transport_gives_its_address_back_while_a_child_holds_it() {
        fn listen(address: &CString) -> Option<*mut HewTransport> {
            // SAFETY: the constructor returns an owned transport.
            let transport = unsafe { hew_transport_tcp_new() };
            // SAFETY: transport and address are valid for this call.
            let listened = unsafe {
                ((*(*transport).ops).listen.unwrap())((*transport).r#impl, address.as_ptr())
            };
            if listened == 0 {
                Some(transport)
            } else {
                destroy(transport);
                None
            }
        }
        fn destroy(transport: *mut HewTransport) {
            // SAFETY: the transport came from hew_transport_tcp_new and is
            // destroyed and reclaimed once.
            unsafe {
                ((*(*transport).ops).destroy.unwrap())((*transport).r#impl);
                drop(Box::from_raw(transport));
            }
        }

        let server = listen(&CString::new("127.0.0.1:0").unwrap()).expect("listen");
        // SAFETY: server is a bound TCP transport.
        let port = unsafe { hew_transport_tcp_bound_port(server) }.expect("bound port");
        let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
        let child = ForkedChild::hold_descriptors();
        destroy(server);
        let again = listen(&address);
        drop(child);
        destroy(again.expect("the destroyed transport's address should be free"));
    }

    #[test]
    fn remote_ip_class_classifies_loopback_and_routable() {
        use crate::peer_binding::RemoteIpClass;
        let loopback_v4: SocketAddr = "127.0.0.1:9".parse().unwrap();
        let loopback_v6: SocketAddr = "[::1]:9".parse().unwrap();
        let routable_v4: SocketAddr = "203.0.113.7:9".parse().unwrap();
        let routable_v6: SocketAddr = "[2001:db8::1]:9".parse().unwrap();
        assert_eq!(
            classify_remote_socket_addr(loopback_v4),
            RemoteIpClass::Loopback
        );
        assert_eq!(
            classify_remote_socket_addr(loopback_v6),
            RemoteIpClass::Loopback
        );
        assert_eq!(
            classify_remote_socket_addr(routable_v4),
            RemoteIpClass::NonLoopback
        );
        assert_eq!(
            classify_remote_socket_addr(routable_v6),
            RemoteIpClass::NonLoopback
        );
    }

    #[test]
    fn remote_ip_class_unknown_for_null_and_stub_transport() {
        use crate::peer_binding::RemoteIpClass;
        // Null transport ⇒ Unknown (strict, fail-closed).
        // SAFETY: the accessor is null-safe.
        let null_class = unsafe { hew_transport_conn_remote_ip_class(std::ptr::null_mut(), 0) };
        assert_eq!(null_class, RemoteIpClass::Unknown);
        // A stub transport with a foreign ops table ⇒ Unknown (neither TCP nor
        // quic-mesh ops identity matches).
        let ops = Box::new(HewTransportOps {
            connect: None,
            listen: None,
            accept: None,
            send: None,
            recv: None,
            close_conn: None,
            destroy: None,
        });
        let mut transport = HewTransport {
            ops: &raw const *ops,
            r#impl: std::ptr::null_mut(),
        };
        // SAFETY: transport is a valid stack value for the duration of the call.
        let stub_class = unsafe { hew_transport_conn_remote_ip_class(&raw mut transport, 3) };
        assert_eq!(stub_class, RemoteIpClass::Unknown);
        drop(ops);
    }

    #[test]
    fn remote_ip_class_reads_tcp_peer_addr_as_loopback() {
        use crate::peer_binding::RemoteIpClass;
        // A real TCP transport with an accepted loopback connection classifies
        // the endpoint as Loopback via the stored socket's peer_addr.
        // SAFETY: constructors return owned transport pointers.
        let server = unsafe { hew_transport_tcp_new() };
        assert!(!server.is_null());
        let addr = CString::new("127.0.0.1:0").unwrap();
        // SAFETY: server + addr valid for this listen call.
        let listen_rc =
            unsafe { ((*(*server).ops).listen.unwrap())((*server).r#impl, addr.as_ptr()) };
        assert_eq!(listen_rc, 0);
        // SAFETY: server is a bound TCP transport.
        let port = unsafe { hew_transport_tcp_bound_port(server) }.expect("bound port");
        let client = std::net::TcpStream::connect(("127.0.0.1", port)).expect("client connect");
        // SAFETY: server valid; accept the inbound connection. A positive timeout
        // makes accept wait for the just-dialed client rather than racing it.
        let conn_id = unsafe { ((*(*server).ops).accept.unwrap())((*server).r#impl, 2000) };
        assert!(conn_id >= 0, "accept should yield a conn id");
        // SAFETY: server + conn_id valid; classify the accepted endpoint.
        let class = unsafe { hew_transport_conn_remote_ip_class(server, conn_id) };
        assert_eq!(class, RemoteIpClass::Loopback);
        drop(client);
        // SAFETY: server was created by hew_transport_tcp_new; destroy it.
        unsafe { ((*(*server).ops).destroy.unwrap())((*server).r#impl) };
        // SAFETY: reclaim the transport box allocated by hew_transport_tcp_new.
        drop(unsafe { Box::from_raw(server) });
    }

    /// The I/O balance check is live: a handle left open at runtime cleanup
    /// exits with the I/O leak status when armed, and passes when not.
    #[test]
    fn io_leak_check_reports_an_open_handle() {
        const CHILD: &str = "HEW_RUNTIME_IO_LEAK_CHILD";
        if std::env::var_os(CHILD).is_some() {
            let (server, _client) = connected_streams();
            let _handle = register_stream(server);
            crate::reactor::io_leak_verdict_after_runtime_cleanup();
            return;
        }
        for armed in [true, false] {
            let mut child = std::process::Command::new(
                std::env::current_exe().expect("resolve current test binary"),
            );
            child
                .arg("transport::tests::io_leak_check_reports_an_open_handle")
                .arg("--exact")
                .arg("--nocapture")
                .arg("--test-threads=1")
                .env(CHILD, "1")
                .env_remove("HEW_IO_LEAK_CHECK");
            if armed {
                child.env("HEW_IO_LEAK_CHECK", "1");
            }
            let output = child.output().expect("spawn isolated test process");
            let stderr = String::from_utf8_lossy(&output.stderr);
            if armed {
                assert_eq!(
                    output.status.code(),
                    Some(crate::reactor::HEW_EXIT_IO_LEAK),
                    "armed check must report the open handle: {stderr}"
                );
                assert!(
                    stderr.contains("hew: I/O leak: 1 handle(s) open"),
                    "{stderr}"
                );
            } else {
                assert!(
                    output.status.success(),
                    "unarmed check must stay silent: {stderr}"
                );
            }
        }
    }

    fn connected_streams() -> (TcpStream, TcpStream) {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
        let addr = listener.local_addr().expect("read listener addr");
        let client = TcpStream::connect(addr).expect("connect loopback peer");
        let (server, _) = listener.accept().expect("accept loopback peer");
        (server, client)
    }

    #[test]
    fn exact_tcp_connection_and_listener_release_valid_handles() {
        run_in_isolated_test_process(
            "transport::tests::exact_tcp_connection_and_listener_release_valid_handles",
            "HEW_RUNTIME_EXACT_TCP_LIFECYCLE",
            || {
                let _guard = crate::runtime_test_guard();
                let bind = CString::new("127.0.0.1:0").unwrap();
                // SAFETY: `bind` is a live NUL-terminated string for this call.
                let listener = unsafe { hew_tcp_listen(bind.as_ptr()) };
                assert!(listener > 0, "producer must return a valid listener handle");
                let port = hew_tcp_listener_local_port(listener);
                assert!(port > 0, "ephemeral listener must expose its bound port");

                let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
                // SAFETY: `address` is a live NUL-terminated string for this call.
                let connection = unsafe { hew_tcp_connect(address.as_ptr()) };
                assert!(
                    connection > 0,
                    "producer must return a valid connection handle"
                );

                assert_eq!(hew_tcp_close(connection), 0);
                assert_eq!(hew_tcp_listener_close(listener), 0);
                assert_eq!(
                    hew_tcp_close(connection),
                    -1,
                    "connection released exactly once"
                );
                assert_eq!(
                    hew_tcp_listener_close(listener),
                    -1,
                    "listener released exactly once"
                );
            },
        );
    }

    /// A broken-pipe outbound `framed_send` must fail closed with `-1` instead
    /// of killing the process with SIGPIPE. This exercises the send-path
    /// defense-in-depth in isolation — `MSG_NOSIGNAL` on Linux/Android
    /// ([`FRAMED_SEND_FLAGS`]) and `SO_NOSIGPIPE` on macOS ([`suppress_sigpipe`])
    /// — WITHOUT installing the process-wide SIGPIPE ignore, so a regression in
    /// either per-socket defense would terminate the test process (a loud
    /// failure) rather than pass silently.
    #[cfg(unix)]
    #[test]
    fn framed_send_to_broken_pipe_fails_closed_without_signal() {
        use std::os::fd::OwnedFd;
        use std::os::unix::net::UnixStream;

        let (near, far) = UnixStream::pair().expect("socketpair");
        // Wrap the near end as the transport's socket type and apply the same
        // macOS SIGPIPE suppression the connection-store path applies.
        let sock: Socket = OwnedFd::from(near).into();
        suppress_sigpipe(&sock);
        // Tear the peer down at the SOCKET level before releasing its fd.
        //
        // `drop(far)` alone returns that fd NUMBER to the process while this
        // suite is running many threads that open sockets and files. If another
        // thread is handed the just-freed number before the send below, the
        // near end is once again connected to something live, `framed_send`
        // writes the whole payload and returns 4096 instead of -1 — a spurious
        // failure of a test whose subject is the SIGPIPE defenses, not fd
        // allocation (see hew-lang/hew#2877). `shutdown` breaks the connection
        // itself, so the precondition no longer depends on the fd slot
        // staying free.
        far.shutdown(Shutdown::Both).expect("shutdown peer");
        drop(far); // release the now-disconnected peer

        // The peer is gone, so the header write inside framed_send hits EPIPE
        // and the function fails closed. Reaching the assertion proves the
        // process was not killed by SIGPIPE.
        let payload = [0xABu8; 4096];
        let rc = framed_send(&sock, &payload);
        assert_eq!(
            rc, -1,
            "framed_send to a broken pipe must fail closed with -1, not raise SIGPIPE"
        );
    }

    fn register_stream(stream: TcpStream) -> c_int {
        tcp_register_owned_stream(stream)
    }

    fn remove_stream(handle: c_int) {
        tcp_release_conn(handle);
    }

    fn register_listener(listener: TcpListener) -> c_int {
        crate::reactor::register(IoObject::TcpListener(listener))
    }

    fn remove_listener(handle: c_int) {
        drop(crate::reactor::unregister(handle));
    }

    /// The two stdlib resource types intentionally publish distinct release
    /// symbols even though the listener shim delegates to the shared close
    /// implementation. Exercise both exported endpoints against live table
    /// entries so lifecycle evidence cannot be satisfied by a similarly named
    /// test that never releases either resource.
    #[test]
    fn tcp_resource_release_symbols_remove_live_handles_exactly_once() {
        let _guard = crate::runtime_test_guard();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
        let address = listener
            .local_addr()
            .expect("read loopback listener address");
        let client = TcpStream::connect(address).expect("connect loopback peer");
        let (server, _) = listener.accept().expect("accept loopback peer");
        let connection_handle = register_stream(server);
        let listener_handle = register_listener(listener);

        assert_eq!(hew_tcp_close(connection_handle), 0);
        assert_eq!(hew_tcp_close(connection_handle), -1);
        assert_eq!(hew_tcp_listener_close(listener_handle), 0);
        assert_eq!(hew_tcp_listener_close(listener_handle), -1);
        drop(client);
    }

    #[derive(Clone, Default)]
    struct TestLogBuffer {
        bytes: Arc<Mutex<Vec<u8>>>,
    }

    impl TestLogBuffer {
        fn contents(&self) -> String {
            let bytes = self.bytes.lock().unwrap_or_else(PoisonError::into_inner);
            String::from_utf8_lossy(&bytes).into_owned()
        }
    }

    struct TestLogWriter {
        bytes: Arc<Mutex<Vec<u8>>>,
    }

    impl io::Write for TestLogWriter {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.bytes
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend_from_slice(buf);
            Ok(buf.len())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    impl<'a> tracing_subscriber::fmt::MakeWriter<'a> for TestLogBuffer {
        type Writer = TestLogWriter;

        fn make_writer(&'a self) -> Self::Writer {
            TestLogWriter {
                bytes: Arc::clone(&self.bytes),
            }
        }
    }

    fn last_error_string() -> Option<String> {
        let ptr = crate::hew_last_error();
        if ptr.is_null() {
            return None;
        }
        // SAFETY: `hew_last_error` returns a NUL-terminated pointer valid until
        // the next error update on this thread.
        Some(
            unsafe { CStr::from_ptr(ptr) }
                .to_string_lossy()
                .into_owned(),
        )
    }

    #[cfg(feature = "profiler")]
    fn read_rust_allocs(payload: &[u8]) -> u64 {
        let (server, mut client) = connected_streams();
        let handle = register_stream(server);
        client.write_all(payload).expect("send payload");
        let before = crate::profiler::allocator::snapshot();
        let bytes = hew_tcp_read(handle);
        let after = crate::profiler::allocator::snapshot();
        // SAFETY: `hew_tcp_read` returns a caller-owned BytesTriple (rc 1).
        unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
        remove_stream(handle);
        after.alloc_count - before.alloc_count
    }

    /// `hew_tcp_connect_timed` with `deadline_ms=0` connects to a
    /// listening loopback peer (no deadline path).
    #[test]
    fn tcp_connect_timed_zero_deadline_connects() {
        let _guard = crate::runtime_test_guard();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
        let addr = listener
            .local_addr()
            .expect("read listener addr")
            .to_string();
        let addr_c = std::ffi::CString::new(addr).expect("addr cstring");
        // SAFETY: addr_c is a valid C string.
        let handle = unsafe { hew_tcp_connect_timed(addr_c.as_ptr(), 0) };
        assert!(handle >= 0, "expected a positive handle, got {handle}");
        // Drain the accept side so the listener doesn't block.
        let (_server, _) = listener.accept().expect("accept loopback");
        remove_stream(handle);
    }

    /// `hew_tcp_connect_timed` honours the deadline against a non-routable
    /// address. RFC 5737 192.0.2.0/24 ("TEST-NET-1") is reserved for
    /// documentation and is guaranteed not to be routed; the connect
    /// attempt cannot succeed and must return -1 inside the deadline.
    ///
    /// This is the regression check for #1415: the scheduler thread must
    /// not be parked beyond the requested deadline.
    #[test]
    fn tcp_connect_deadline() {
        let _guard = crate::runtime_test_guard();
        let addr_c = std::ffi::CString::new("192.0.2.1:65000").expect("addr cstring");
        let start = std::time::Instant::now();
        // SAFETY: addr_c is a valid C string.
        let handle = unsafe { hew_tcp_connect_timed(addr_c.as_ptr(), 200) };
        let elapsed = start.elapsed();
        assert_eq!(handle, -1, "expected connect to fail");
        // Allow generous slack for CI noise but still prove the deadline
        // is enforced (without it the kernel default ~75 s would apply).
        assert!(
            elapsed < std::time::Duration::from_secs(2),
            "connect with 200 ms deadline should return well before 2 s; got {elapsed:?}"
        );
    }

    #[test]
    fn tcp_read_returns_bytes_triple() {
        let _guard = crate::runtime_test_guard();
        let payload = b"hello tcp";
        let (server, mut client) = connected_streams();
        let handle = register_stream(server);
        client.write_all(payload).expect("send payload");

        let bytes = hew_tcp_read(handle);
        // The read owns a fresh refcount-1 buffer holding exactly the payload.
        assert!(!bytes.ptr.is_null(), "non-empty read must own a buffer");
        assert_eq!(bytes.offset, 0);
        assert_eq!(
            bytes.len,
            u32::try_from(payload.len()).expect("payload length fits in u32")
        );
        // SAFETY: `bytes.ptr + offset` is valid for `bytes.len` bytes.
        let read_slice = unsafe {
            std::slice::from_raw_parts(bytes.ptr.add(bytes.offset as usize), bytes.len as usize)
        };
        assert_eq!(read_slice, payload);

        // SAFETY: `hew_tcp_read` transfers ownership of the rc-1 buffer.
        unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
        remove_stream(handle);
    }

    fn unconnected_test_socket() -> Socket {
        Socket::new(Domain::IPV4, Type::STREAM, Some(Protocol::TCP)).unwrap()
    }

    #[test]
    fn socket_slots_preserve_capacity_invalid_ids_and_reuse() {
        for transport in ["tcp", "unix"] {
            let slots = SocketSlots::new(transport);
            for id in [-1, c_int::MAX] {
                assert!(slots.get_conn(id).unwrap().is_none());
                slots.remove_conn(id);
            }
            for index in 0..MAX_CONNS {
                assert_eq!(
                    slots.store_conn(unconnected_test_socket()),
                    c_int::try_from(index).unwrap()
                );
            }
            assert_eq!(
                slots.store_conn(unconnected_test_socket()),
                HEW_CONN_INVALID
            );
            slots.remove_conn(7);
            assert!(slots.get_conn(7).unwrap().is_none());
            assert_eq!(slots.store_conn(unconnected_test_socket()), 7);
            assert!(slots
                .get_conn(c_int::try_from(MAX_CONNS).unwrap())
                .unwrap()
                .is_none());
        }
    }

    #[test]
    fn socket_slots_refuse_reads_and_writes_after_poison() {
        for transport in ["tcp", "unix"] {
            let slots = SocketSlots::new(transport);
            assert_eq!(slots.store_conn(unconnected_test_socket()), 0);
            let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                slots.conns.access(|_| panic!("intentional poison"));
            }));
            assert!(matches!(
                slots.get_conn(0),
                Err(ConnLookupError::Poisoned { transport: label }) if label == transport
            ));
            assert_eq!(
                slots.store_conn(unconnected_test_socket()),
                HEW_CONN_INVALID
            );
            slots.remove_conn(0);
            assert!(slots.conns.read_access(|conns| {
                conns[0].is_some() && conns[1..].iter().all(Option::is_none)
            }));
        }
        crate::hew_clear_error();
    }

    #[test]
    fn tcp_slot_removal_wakes_blocked_reader_while_peer_stays_open() {
        use std::sync::mpsc::{self, RecvTimeoutError};
        use std::time::Duration;

        let (server, peer) = connected_streams();
        let slots = SocketSlots::new("tcp");
        let id = slots.store_conn(server.into());
        let socket = slots.get_conn(id).unwrap().unwrap();
        socket
            .set_read_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        let (started_tx, started_rx) = mpsc::channel();
        let (done_tx, done_rx) = mpsc::channel();
        let reader = std::thread::spawn(move || {
            started_tx.send(()).unwrap();
            let mut bytes = [0u8; 8];
            done_tx.send(framed_recv(&socket, &mut bytes)).unwrap();
        });
        started_rx.recv_timeout(Duration::from_secs(1)).unwrap();
        let before_close = done_rx.recv_timeout(Duration::from_millis(50));
        slots.remove_conn(id);
        let after_close = done_rx.recv_timeout(Duration::from_secs(1));
        // Close the peer only after observing local cancellation, including on
        // failure, so a regression cannot leave the reader behind in the suite.
        drop(peer);
        reader.join().unwrap();
        assert_eq!(before_close, Err(RecvTimeoutError::Timeout));
        assert_eq!(after_close, Ok(-1));
        assert!(slots.get_conn(id).unwrap().is_none());
    }

    #[test]
    fn tcp_slot_cancel_wakes_blocked_reader_and_keeps_its_slot() {
        let (server, peer) = connected_streams();
        let slots = SocketSlots::new("tcp");
        let id = slots.store_conn(server.into());
        let socket = slots.get_conn(id).unwrap().unwrap();
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut bytes = [0u8; 8];
            done_tx.send(framed_recv(&socket, &mut bytes)).unwrap();
        });
        // The reader has no read timeout and the peer stays open, so only the
        // cancellation can complete it.
        slots.cancel_all();
        let woken = done_rx.recv_timeout(std::time::Duration::from_secs(30));
        drop(peer);
        reader.join().unwrap();
        assert_eq!(woken, Ok(-1));
        // The owner still holds its handle: the slot is not recycled until it
        // closes it.
        assert!(slots.get_conn(id).unwrap().is_some());
        assert_ne!(slots.store_conn(unconnected_test_socket()), id);
        slots.remove_conn(id);
        assert!(slots.get_conn(id).unwrap().is_none());
    }

    #[cfg(unix)]
    fn assert_slot_removal_shuts_down_clones(
        transport: &'static str,
        socket: Socket,
        _peer: Socket,
    ) {
        let slots = SocketSlots::new(transport);
        let id = slots.store_conn(socket);
        assert_eq!(id, 0);
        let clone = slots.get_conn(id).unwrap().unwrap();
        clone
            .set_read_timeout(Some(std::time::Duration::from_secs(5)))
            .unwrap();
        slots.remove_conn(id);
        assert!(slots.get_conn(id).unwrap().is_none());
        // The peer remains open and the clone retains its descriptor. Removal
        // must shut it down; dropping only the table's socket would time out.
        let mut buf = [std::mem::MaybeUninit::<u8>::uninit()];
        assert_eq!(clone.recv(&mut buf).unwrap(), 0);
    }

    #[cfg(unix)]
    #[test]
    fn tcp_and_unix_slot_removal_shuts_down_retained_clones() {
        let (server, peer) = connected_streams();
        assert_slot_removal_shuts_down_clones("tcp", server.into(), peer.into());
        let (server, peer) = std::os::unix::net::UnixStream::pair().unwrap();
        assert_slot_removal_shuts_down_clones("unix", server.into(), peer.into());
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn tcp_get_conn_reports_poison_instead_of_missing_conn() {
        let _guard = crate::runtime_test_guard();
        crate::hew_clear_error();
        let tcp = TcpTransport::new();
        assert!(matches!(tcp.slots.get_conn(0), Ok(None)));

        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            tcp.slots.conns.access(|conns| {
                conns[0] = None;
                panic!("intentional poison");
            });
        }));

        let logs = TestLogBuffer::default();
        let subscriber = tracing_subscriber::fmt()
            .with_ansi(false)
            .without_time()
            .with_target(false)
            .with_writer(logs.clone())
            .finish();

        tracing::subscriber::with_default(subscriber, || {
            assert!(matches!(
                tcp.slots.get_conn(0),
                Err(ConnLookupError::Poisoned { transport: "tcp" })
            ));
            assert!(matches!(
                tcp.slots.get_conn(0),
                Err(ConnLookupError::Poisoned { transport: "tcp" })
            ));
        });

        let last_error =
            last_error_string().expect("poisoned lookup should update the thread-local error");
        assert!(
            last_error.contains("tcp transport connection table poisoned while looking up conn 0"),
            "unexpected last error: {last_error}"
        );
        let log_output = logs.contents();
        assert_eq!(
            log_output
                .matches("tcp transport connection table poisoned while looking up conn 0")
                .count(),
            1,
            "poison should be logged once, saw logs:\n{log_output}"
        );
        crate::hew_clear_error();
    }

    #[cfg(feature = "profiler")]
    #[test]
    fn tcp_write_streams_bytes_without_rust_allocating() {
        run_in_isolated_test_process(
            "transport::tests::tcp_write_streams_bytes_without_rust_allocating",
            "HEW_RUNTIME_TCP_WRITE_ALLOC_TEST",
            || {
                let _guard = crate::runtime_test_guard();
                let payload = b"bytes over tcp";
                let (server, mut client) = connected_streams();
                let handle = register_stream(server);
                // The bytes buffer is built via the libc-backed bytes allocator
                // BEFORE the snapshot, so it is not counted; the Rust
                // GlobalAlloc counter must stay flat across the write.
                // SAFETY: `payload` is valid for `payload.len()` bytes.
                let bytes = unsafe {
                    crate::bytes::hew_bytes_from_static(
                        payload.as_ptr(),
                        u32::try_from(payload.len()).expect("payload length fits in u32"),
                    )
                };

                let before = crate::profiler::allocator::snapshot();
                // SAFETY: `bytes` is a valid caller-owned BytesTriple.
                let written = unsafe { hew_tcp_write(handle, std::ptr::addr_of!(bytes)) };
                let after = crate::profiler::allocator::snapshot();
                let expected_written =
                    c_int::try_from(payload.len()).expect("payload length fits in c_int");
                assert_eq!(written, expected_written);
                assert_eq!(
                    after.alloc_count - before.alloc_count,
                    0,
                    "tcp write should not allocate Rust heap scratch buffers"
                );

                let mut received = vec![0u8; payload.len()];
                client
                    .read_exact(&mut received)
                    .expect("read back written payload");
                assert_eq!(received, payload);

                // SAFETY: `bytes` owns a refcount-1 buffer allocated above.
                unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
                remove_stream(handle);
            },
        );
    }

    // Windows loopback may absorb this payload within the timeout. Its
    // backpressure oracle is tests/vertical-slice/accept/tcp_write_backpressure.hew.
    #[cfg(not(windows))]
    #[test]
    fn tcp_write_surfaces_backpressure_errno_when_send_buffer_full() {
        run_in_isolated_test_process(
            "transport::tests::tcp_write_surfaces_backpressure_errno_when_send_buffer_full",
            "HEW_RUNTIME_TCP_WRITE_BACKPRESSURE",
            || {
                let _guard = crate::runtime_test_guard();
                // A connected pair where the peer NEVER reads. Writing past the
                // combined send+receive buffer capacity blocks; a short write
                // timeout converts that block into an EAGAIN/EWOULDBLOCK (Unix)
                // or WSAETIMEDOUT (Windows) error — the backpressure signal.
                let (server, _client) = connected_streams();
                let handle = register_stream(server);
                // Bound the wait: without a timeout a full buffer blocks forever.
                assert_eq!(
                    hew_tcp_set_write_timeout(handle, 100),
                    0,
                    "set_write_timeout should succeed on a valid handle"
                );

                // Drain any stale thread-local errno from earlier setup so the
                // value we read after the failing write is the write's own.
                let _ = hew_cabi::sink::take_last_errno();

                // 16 MiB payload: reliably exceeds the combined loopback send +
                // receive buffer on Linux and macOS (default ~144 KiB send +
                // ~399 KiB receive; payloads ≥ 2 MiB block within the 100 ms
                // timeout on those platforms).
                //
                let payload = vec![b'x'; 16 * 1024 * 1024];
                // SAFETY: `payload` is valid for `payload.len()` bytes.
                let bytes = unsafe {
                    crate::bytes::hew_bytes_from_static(
                        payload.as_ptr(),
                        u32::try_from(payload.len()).expect("payload length fits in u32"),
                    )
                };

                let errors_before = tcp_counters_snapshot().error_count;
                // SAFETY: `bytes` is a valid caller-owned BytesTriple.
                let written = unsafe { hew_tcp_write(handle, std::ptr::addr_of!(bytes)) };
                let errors_after = tcp_counters_snapshot().error_count;

                assert_eq!(
                    written, -1,
                    "a write that cannot complete within the timeout must report failure, \
                     not silently succeed"
                );

                // The surfaced errno must map to a backpressure outcome: EAGAIN
                // (Linux 11 / macOS 35), EWOULDBLOCK (== EAGAIN), or a write
                // timeout (Linux ETIMEDOUT 110 / macOS 60).
                let errno = hew_cabi::sink::take_last_errno();
                assert!(
                    matches!(errno, 11 | 35 | 60 | 110),
                    "write-timeout failure must surface a backpressure errno \
                     (EAGAIN/EWOULDBLOCK/ETIMEDOUT), got {errno}"
                );

                // Backpressure is flow control, not a transport fault: the error
                // counter must NOT increment for WouldBlock/TimedOut.
                assert_eq!(
                    errors_after, errors_before,
                    "backpressure (WouldBlock/TimedOut) must not count as a TCP error"
                );

                // SAFETY: `bytes` owns a refcount-1 buffer allocated above.
                unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
                remove_stream(handle);
            },
        );
    }

    #[test]
    fn tcp_write_invalid_handle_surfaces_ebadf() {
        run_in_isolated_test_process(
            "transport::tests::tcp_write_invalid_handle_surfaces_ebadf",
            "HEW_RUNTIME_TCP_WRITE_EBADF",
            || {
                let _guard = crate::runtime_test_guard();
                let _ = hew_cabi::sink::take_last_errno();
                let payload = b"x";
                // SAFETY: `payload` is valid for `payload.len()` bytes.
                let bytes = unsafe {
                    crate::bytes::hew_bytes_from_static(
                        payload.as_ptr(),
                        u32::try_from(payload.len()).expect("payload length fits in u32"),
                    )
                };
                // 9999 is not a registered connection handle.
                // SAFETY: `bytes` is a valid caller-owned BytesTriple.
                let written = unsafe { hew_tcp_write(9999, std::ptr::addr_of!(bytes)) };
                assert_eq!(written, -1, "write to an invalid handle must fail");
                assert_eq!(
                    hew_cabi::sink::take_last_errno(),
                    9,
                    "an invalid connection handle must surface EBADF (9)"
                );
                // SAFETY: `bytes` owns a refcount-1 buffer allocated above.
                unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
            },
        );
    }

    /// Mirror `hew_sched_init`'s process-wide SIGPIPE ignore so a broadcast
    /// write to a reset peer fails closed with EPIPE instead of killing the
    /// isolated test process (broadcast writes use plain cloned `TcpStream`s
    /// with no per-send `MSG_NOSIGNAL`).
    #[cfg(unix)]
    fn ignore_sigpipe() {
        // SAFETY: installing SIG_IGN carries no handler state.
        unsafe { libc::signal(libc::SIGPIPE, libc::SIG_IGN) };
    }

    /// Force an RST on close: `SO_LINGER{on, 0}` then drop. The registered peer
    /// then observes ECONNRESET on read and its writes fail deterministically
    /// (a plain FIN close would let the first post-close write succeed into
    /// the kernel buffer).
    #[cfg(unix)]
    fn reset_client(client: TcpStream) {
        let sock = Socket::from(client);
        sock.set_linger(Some(std::time::Duration::ZERO))
            .expect("set SO_LINGER{on,0}");
        drop(sock);
    }

    /// Clone a probe of the server stream and bound its reads BEFORE the peer
    /// is reset: macOS rejects `setsockopt(SO_RCVTIMEO)` with EINVAL once the
    /// connection has already been torn down.
    #[cfg(unix)]
    fn probe_with_timeout(server: &TcpStream) -> TcpStream {
        let probe = server.try_clone().expect("clone server probe");
        probe
            .set_read_timeout(Some(std::time::Duration::from_secs(5)))
            .expect("set probe read timeout");
        probe
    }

    /// Block until `probe` (a clone of the registered server stream, with a
    /// read timeout already set) observes the peer reset, so a subsequent
    /// broadcast write fails deterministically instead of racing the
    /// in-flight RST.
    #[cfg(unix)]
    fn await_peer_reset(probe: &mut TcpStream) {
        let mut buf = [0u8; 16];
        loop {
            match probe.read(&mut buf) {
                Ok(0) => break, // EOF: peer closed
                Ok(_) => {}
                Err(e) if matches!(e.kind(), ErrorKind::WouldBlock | ErrorKind::TimedOut) => {
                    panic!("peer reset not observed within the probe timeout")
                }
                Err(_) => break, // ECONNRESET: reset observed
            }
        }
    }

    /// Wrap `hew_tcp_broadcast_except` for the delivery tests: build a
    /// caller-owned `BytesTriple` over `payload`, broadcast, drop the buffer,
    /// return the status.
    fn broadcast_bytes(exclude: c_int, payload: &[u8]) -> c_int {
        // SAFETY: `payload` is valid for `payload.len()` bytes.
        let bytes = unsafe {
            crate::bytes::hew_bytes_from_static(
                payload.as_ptr(),
                u32::try_from(payload.len()).expect("payload length fits in u32"),
            )
        };
        // SAFETY: `bytes` is a valid caller-owned BytesTriple.
        let status = unsafe { hew_tcp_broadcast_except(exclude, std::ptr::addr_of!(bytes)) };
        // SAFETY: `bytes` owns a refcount-1 buffer allocated above.
        unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
        status
    }

    #[cfg(unix)]
    #[test]
    fn broadcast_all_recipients_fail_returns_neg1_with_errno() {
        run_in_isolated_test_process(
            "transport::tests::broadcast_all_recipients_fail_returns_neg1_with_errno",
            "HEW_RUNTIME_TCP_BROADCAST_ALL_FAIL",
            || {
                let _guard = crate::runtime_test_guard();
                ignore_sigpipe();
                let (server, client) = connected_streams();
                let mut probe = probe_with_timeout(&server);
                let handle = register_stream(server);
                reset_client(client);
                await_peer_reset(&mut probe);
                let _ = hew_cabi::sink::take_last_errno();

                let status = broadcast_bytes(-1, b"payload after reset");

                assert_eq!(
                    status, -1,
                    "a broadcast whose only eligible recipient's write failed must \
                     report -1, not collapse into a success-shaped count"
                );
                assert_ne!(
                    hew_cabi::sink::take_last_errno(),
                    0,
                    "the failed write's OS errno must be recorded in the shared thread-local"
                );
                remove_stream(handle);
            },
        );
    }

    #[cfg(unix)]
    #[test]
    fn broadcast_partial_failure_still_delivers_healthy_and_reports_neg1() {
        run_in_isolated_test_process(
            "transport::tests::broadcast_partial_failure_still_delivers_healthy_and_reports_neg1",
            "HEW_RUNTIME_TCP_BROADCAST_PARTIAL",
            || {
                let _guard = crate::runtime_test_guard();
                ignore_sigpipe();
                let (healthy_server, mut healthy_client) = connected_streams();
                let healthy_handle = register_stream(healthy_server);
                let (dead_server, dead_client) = connected_streams();
                let mut probe = probe_with_timeout(&dead_server);
                let dead_handle = register_stream(dead_server);
                reset_client(dead_client);
                await_peer_reset(&mut probe);
                let _ = hew_cabi::sink::take_last_errno();

                let status = broadcast_bytes(-1, b"partial fan-out");

                assert_eq!(
                    status, -1,
                    "any eligible recipient's failure must surface as -1 even when \
                     other recipients were delivered to"
                );
                assert_ne!(
                    hew_cabi::sink::take_last_errno(),
                    0,
                    "the failed write's OS errno must be recorded in the shared thread-local"
                );

                // Best-effort delivery preserved: the healthy peer still
                // received the message with the appended newline.
                healthy_client
                    .set_read_timeout(Some(std::time::Duration::from_secs(5)))
                    .expect("set healthy client read timeout");
                let expected = b"partial fan-out\n";
                let mut received = vec![0u8; expected.len()];
                healthy_client
                    .read_exact(&mut received)
                    .expect("healthy recipient must still receive the broadcast");
                assert_eq!(
                    received, expected,
                    "healthy recipient must receive the exact message + newline"
                );

                remove_stream(healthy_handle);
                remove_stream(dead_handle);
            },
        );
    }

    #[test]
    fn broadcast_all_success_returns_delivered_count() {
        run_in_isolated_test_process(
            "transport::tests::broadcast_all_success_returns_delivered_count",
            "HEW_RUNTIME_TCP_BROADCAST_SUCCESS",
            || {
                let _guard = crate::runtime_test_guard();
                let (server_a, mut client_a) = connected_streams();
                let handle_a = register_stream(server_a);
                let (server_b, mut client_b) = connected_streams();
                let excluded_handle = register_stream(server_b);
                let _ = hew_cabi::sink::take_last_errno();

                let status = broadcast_bytes(excluded_handle, b"hello room");

                assert_eq!(
                    status, 1,
                    "exactly one eligible recipient must be counted as delivered"
                );
                assert_eq!(
                    hew_cabi::sink::take_last_errno(),
                    0,
                    "a fully successful broadcast must not record an errno"
                );

                client_a
                    .set_read_timeout(Some(std::time::Duration::from_secs(5)))
                    .expect("set recipient read timeout");
                let expected = b"hello room\n";
                let mut received = vec![0u8; expected.len()];
                client_a
                    .read_exact(&mut received)
                    .expect("the eligible recipient must receive the broadcast");
                assert_eq!(
                    received, expected,
                    "message must arrive with the appended newline"
                );

                // The excluded connection receives nothing: a bounded read
                // times out instead of yielding data.
                client_b
                    .set_read_timeout(Some(std::time::Duration::from_millis(200)))
                    .expect("set excluded client read timeout");
                let mut buf = [0u8; 8];
                let excluded_read = client_b.read(&mut buf);
                assert!(
                    matches!(
                        &excluded_read,
                        Err(e) if matches!(e.kind(), ErrorKind::WouldBlock | ErrorKind::TimedOut)
                    ),
                    "excluded connection must receive nothing, got {excluded_read:?}"
                );

                remove_stream(handle_a);
                remove_stream(excluded_handle);
            },
        );
    }

    #[test]
    fn broadcast_zero_eligible_recipients_returns_zero() {
        run_in_isolated_test_process(
            "transport::tests::broadcast_zero_eligible_recipients_returns_zero",
            "HEW_RUNTIME_TCP_BROADCAST_ZERO",
            || {
                let _guard = crate::runtime_test_guard();
                let (handle, _client) = tcp_socketpair_conn_for_test();
                let _ = hew_cabi::sink::take_last_errno();

                // The only registered connection is the excluded one.
                let status = broadcast_bytes(handle, b"nobody eligible");

                assert_eq!(
                    status, 0,
                    "no eligible recipients is clean success (0), distinct from failure (-1)"
                );
                assert_eq!(
                    hew_cabi::sink::take_last_errno(),
                    0,
                    "nothing-to-do must not record an errno"
                );
                tcp_close_raw_for_test(handle);
            },
        );
    }

    #[cfg(feature = "profiler")]
    #[test]
    fn tcp_read_stays_at_zero_rust_allocs_across_payload_sizes() {
        run_in_isolated_test_process(
            "transport::tests::tcp_read_stays_at_zero_rust_allocs_across_payload_sizes",
            "HEW_RUNTIME_TCP_READ_ALLOC_TEST",
            || {
                let _guard = crate::runtime_test_guard();
                let small = read_rust_allocs(b"x");
                let large_payload = vec![b'x'; 4096];
                let large = read_rust_allocs(&large_payload);
                assert_eq!(
                    small, large,
                    "tcp read Rust allocator cost should stay constant across payload sizes"
                );
                assert!(
                    large == 0,
                    "tcp read should stay at zero Rust allocator calls, saw {large}"
                );
            },
        );
    }

    #[test]
    fn tcp_counters_zero_init() {
        run_in_isolated_test_process(
            "transport::tests::tcp_counters_zero_init",
            "HEW_RUNTIME_TCP_COUNTERS_ZERO_INIT",
            || {
                let _guard = crate::runtime_test_guard();
                assert_eq!(tcp_counters_snapshot(), TcpCountersSnapshot::default());
            },
        );
    }

    #[test]
    fn tcp_counters_read_write_increment() {
        run_in_isolated_test_process(
            "transport::tests::tcp_counters_read_write_increment",
            "HEW_RUNTIME_TCP_COUNTERS_RW",
            || {
                let _guard = crate::runtime_test_guard();
                let payload = b"hello tcp counters";
                let (server, mut client) = connected_streams();
                let handle = register_stream(server);
                let before = tcp_counters_snapshot();

                // SAFETY: `payload` is valid for `payload.len()` bytes.
                let bytes = unsafe {
                    crate::bytes::hew_bytes_from_static(
                        payload.as_ptr(),
                        u32::try_from(payload.len()).expect("payload length fits in u32"),
                    )
                };

                // SAFETY: `bytes` is a valid caller-owned BytesTriple.
                let written = unsafe { hew_tcp_write(handle, std::ptr::addr_of!(bytes)) };
                assert_eq!(
                    written,
                    c_int::try_from(payload.len()).expect("payload length fits in c_int")
                );

                let mut echoed = vec![0u8; payload.len()];
                client
                    .read_exact(&mut echoed)
                    .expect("read payload from writer");
                assert_eq!(echoed, payload);

                client.write_all(payload).expect("send payload to reader");
                let read_bytes = hew_tcp_read(handle);
                let read_len = i64::from(read_bytes.len);
                assert_eq!(
                    read_len,
                    i64::try_from(payload.len()).expect("payload length fits in i64")
                );

                let after = tcp_counters_snapshot();
                assert_eq!(
                    after.bytes_written - before.bytes_written,
                    u64::try_from(payload.len()).expect("payload length fits in u64")
                );
                assert_eq!(
                    after.bytes_read - before.bytes_read,
                    u64::try_from(payload.len()).expect("payload length fits in u64")
                );

                // SAFETY: both triples own a refcount-1 buffer.
                unsafe {
                    crate::bytes::hew_bytes_drop(bytes.ptr);
                    crate::bytes::hew_bytes_drop(read_bytes.ptr);
                }
                remove_stream(handle);
            },
        );
    }

    #[test]
    fn tcp_counters_accept_connect_increment() {
        run_in_isolated_test_process(
            "transport::tests::tcp_counters_accept_connect_increment",
            "HEW_RUNTIME_TCP_COUNTERS_ACCEPT_CONNECT",
            || {
                let _guard = crate::runtime_test_guard();
                let listener = TcpListener::bind("127.0.0.1:0").expect("bind loopback listener");
                let addr = listener.local_addr().expect("read listener addr");
                let listener_handle = register_listener(listener);
                let before = tcp_counters_snapshot();
                let addr_cstr = CString::new(addr.to_string()).expect("listener addr has no nuls");

                let accept_thread = std::thread::spawn(move || {
                    let accepted = hew_tcp_accept(listener_handle);
                    assert!(accepted >= 0, "accept returned valid handle");
                    remove_stream(accepted);
                    remove_listener(listener_handle);
                });

                // SAFETY: `addr_cstr` is a valid NUL-terminated address string.
                let conn = unsafe { hew_tcp_connect(addr_cstr.as_ptr()) };
                assert!(conn >= 0, "connect returned valid handle");
                remove_stream(conn);
                accept_thread.join().expect("join accept thread");

                let after = tcp_counters_snapshot();
                assert_eq!(after.accept_count - before.accept_count, 1);
                assert_eq!(after.connect_count - before.connect_count, 1);
            },
        );
    }

    #[test]
    fn tcp_counters_error_policy() {
        run_in_isolated_test_process(
            "transport::tests::tcp_counters_error_policy",
            "HEW_RUNTIME_TCP_COUNTERS_ERRORS",
            || {
                let _guard = crate::runtime_test_guard();
                let unused_listener =
                    TcpListener::bind("127.0.0.1:0").expect("bind unused-port probe listener");
                let unused_addr = unused_listener
                    .local_addr()
                    .expect("read unused-port probe addr");
                drop(unused_listener);

                let connect_addr =
                    CString::new(unused_addr.to_string()).expect("addr contains no interior nuls");
                let before_connect = tcp_counters_snapshot();
                // SAFETY: `connect_addr` is a valid address string.
                let result = unsafe { hew_tcp_connect(connect_addr.as_ptr()) };
                assert_eq!(result, -1, "connect to unused port should fail");
                let after_connect = tcp_counters_snapshot();
                assert_eq!(after_connect.error_count - before_connect.error_count, 1);

                let (server, _client) = connected_streams();
                server
                    .set_nonblocking(true)
                    .expect("set server stream nonblocking");
                let handle = register_stream(server);
                let before_read = tcp_counters_snapshot();
                let read_bytes = hew_tcp_read(handle);
                let after_read = tcp_counters_snapshot();
                assert_eq!(
                    after_read.error_count - before_read.error_count,
                    0,
                    "WouldBlock must not count as a TCP error"
                );
                // WouldBlock yields an empty triple (null ptr); drop is a no-op.
                assert!(read_bytes.ptr.is_null());
                // SAFETY: a null ptr is a valid no-op for hew_bytes_drop.
                unsafe { crate::bytes::hew_bytes_drop(read_bytes.ptr) };
                remove_stream(handle);

                // Explicit filter policy regression: WouldBlock, Interrupted,
                // and TimedOut must not bump error_count (e.g. TimedOut can
                // arise from user-configured SO_RCVTIMEO on Windows).
                let before_filter = tcp_counters_snapshot();
                record_tcp_error_kind(ErrorKind::WouldBlock);
                record_tcp_error_kind(ErrorKind::Interrupted);
                record_tcp_error_kind(ErrorKind::TimedOut);
                let after_filter = tcp_counters_snapshot();
                assert_eq!(
                    after_filter.error_count, before_filter.error_count,
                    "WouldBlock/Interrupted/TimedOut must not count as TCP errors"
                );
                record_tcp_error_kind(ErrorKind::ConnectionReset);
                let after_reset = tcp_counters_snapshot();
                assert_eq!(
                    after_reset.error_count - after_filter.error_count,
                    1,
                    "real I/O errors must bump error_count"
                );
            },
        );
    }

    #[test]
    fn tcp_counters_bytes_written_are_monotonic_under_concurrency() {
        run_in_isolated_test_process(
            "transport::tests::tcp_counters_bytes_written_are_monotonic_under_concurrency",
            "HEW_RUNTIME_TCP_COUNTERS_CONCURRENCY",
            || {
                let _guard = crate::runtime_test_guard();
                let payload = Arc::new(*b"tcp-counter-payload");
                let writes_per_thread = 32usize;
                let thread_count = 6usize;
                let total_expected = payload.len() * writes_per_thread * thread_count;
                let (server, mut client) = connected_streams();
                let handle = register_stream(server);
                let before = tcp_counters_snapshot();

                let reader = std::thread::spawn(move || {
                    let mut received = vec![0u8; total_expected];
                    client
                        .read_exact(&mut received)
                        .expect("drain concurrent writes");
                });

                let mut writers = Vec::new();
                for _ in 0..thread_count {
                    let payload = Arc::clone(&payload);
                    writers.push(std::thread::spawn(move || {
                        for _ in 0..writes_per_thread {
                            // SAFETY: `payload` is valid for its full length.
                            let bytes = unsafe {
                                crate::bytes::hew_bytes_from_static(
                                    payload.as_ptr(),
                                    u32::try_from(payload.len())
                                        .expect("payload length fits in u32"),
                                )
                            };
                            // SAFETY: `bytes` is a valid caller-owned BytesTriple.
                            let written =
                                unsafe { hew_tcp_write(handle, std::ptr::addr_of!(bytes)) };
                            assert_eq!(
                                written,
                                c_int::try_from(payload.len())
                                    .expect("payload length fits in c_int")
                            );
                            // SAFETY: `bytes` owns a refcount-1 buffer above.
                            unsafe { crate::bytes::hew_bytes_drop(bytes.ptr) };
                        }
                    }));
                }

                for writer in writers {
                    writer.join().expect("join writer thread");
                }
                reader.join().expect("join reader thread");

                let after = tcp_counters_snapshot();
                assert_eq!(
                    after.bytes_written - before.bytes_written,
                    u64::try_from(total_expected).expect("total expected bytes fit in u64")
                );
                remove_stream(handle);
            },
        );
    }
}

/// Broadcast one message to all open TCP connections except `exclude_conn`.
///
/// Appends `\n` if not already present. Delivery is best-effort: every
/// eligible recipient is attempted even after an earlier one fails, so a
/// single dead peer never denies delivery to the healthy ones.
///
/// Returns:
/// - `n > 0` — delivered to `n` eligible recipients; no eligible write failed.
/// - `0` — no eligible recipients (empty table, or only the excluded
///   connection); clean success, nothing to do.
/// - `-1` — at least one eligible recipient's clone or write failed; the
///   first failure's message and OS errno are recorded in the shared
///   thread-local (read via `hew_stream_last_error` /
///   `hew_stream_last_errno`).
///
/// # Safety
///
/// `msg` must be a valid, non-null pointer to a `BytesTriple` whose active
/// region `[offset, offset + len)` contains valid UTF-8 text.
/// (codegen passes the triple's alloca
/// address rather than the struct value — the previous `*const c_char`
/// signature ignored `offset` and only worked by accident when offset==0.)
#[no_mangle]
pub unsafe extern "C" fn hew_tcp_broadcast_except(
    exclude_conn: c_int,
    msg: *const crate::bytes::BytesTriple,
) -> c_int {
    cabi_guard!(msg.is_null(), {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_broadcast_except: null message pointer".into(),
            22, // EINVAL: Invalid argument
        );
        -1
    });
    // SAFETY: caller guarantees `msg` points to a valid BytesTriple.
    let triple = unsafe { &*msg };
    let active = if triple.len == 0 || triple.ptr.is_null() {
        b"" as &[u8]
    } else {
        // SAFETY: BytesTriple invariant: ptr+offset..ptr+offset+len is valid.
        unsafe {
            std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
        }
    };
    let Ok(text) = std::str::from_utf8(active) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_broadcast_except: invalid UTF-8 in message".into(),
            22, // EINVAL: Invalid argument
        );
        return -1;
    };
    let mut recipients = 0usize;
    let mut first_failure: Option<(String, i32)> = None;
    let mut note_failure = |msg: String, e: &std::io::Error| {
        if first_failure.is_none() {
            first_failure = Some((msg, e.raw_os_error().unwrap_or(0)));
        }
    };
    for slot in crate::reactor::slots() {
        let Some(mut stream) = slot.stream() else {
            continue;
        };
        if slot.handle() == exclude_conn {
            continue;
        }
        if let Err(e) = stream.write_all(text.as_bytes()) {
            note_failure(format!("hew_tcp_broadcast_except: {e}"), &e);
            continue;
        }
        // The appended-newline write feeds the same failure accounting as
        // the body write: a newline that fails after a successful body
        // write still marks the broadcast failed (`-1`).
        if !text.ends_with('\n') {
            if let Err(e) = stream.write_all(b"\n") {
                note_failure(format!("hew_tcp_broadcast_except: {e}"), &e);
                continue;
            }
        }
        recipients += 1;
    }
    if let Some((msg, errno)) = first_failure {
        hew_cabi::sink::set_last_error_with_errno(msg, errno);
        return -1;
    }
    #[expect(
        clippy::cast_possible_truncation,
        reason = "recipient count is small in demos"
    )]
    #[expect(
        clippy::cast_possible_wrap,
        reason = "recipient count is small in demos"
    )]
    {
        recipients as c_int
    }
}

/// Stable native actor identity used by the TLS and WebSocket attachment
/// callbacks.
pub type NativeActorToken = crate::lifetime::local_handles::HewLocalPidId;

/// Generated adapter: copies borrowed input into the compiler's typed message.
pub type AttachCallback = unsafe extern "C" fn(usize, *const u8, usize) -> i32;

/// An attachment retains an immutable identity, never an actor allocation.
/// Every observation resolves the original incarnation through the live registry;
/// generated delivery separately pins native admission through the stable token.
#[derive(Clone, Copy, Debug)]
pub struct NativeAttachment {
    token: NativeActorToken,
    pub(crate) incarnation: crate::lifetime::live_actors::ActorIncarnation,
    data: AttachCallback,
    close: AttachCallback,
}

impl NativeAttachment {
    /// Capture a live destination and the generated adapters for its protocol.
    ///
    /// # Safety
    /// Both callbacks must match this destination's generated protocol. Data
    /// accepts every borrowed slice for the duration of the call; close accepts
    /// null input with length zero. Each callback owns its allocations on refusal.
    pub unsafe fn new(
        token: NativeActorToken,
        data: AttachCallback,
        close: AttachCallback,
    ) -> Option<Self> {
        let pin = crate::lifetime::live_actors::pin_actor(token)?;
        // SAFETY: the registry pin keeps the actor alive during capture.
        let incarnation =
            unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pin.as_ptr()) };
        let target = Self {
            token,
            incarnation,
            data,
            close,
        };
        target.is_alive().then_some(target)
    }

    /// Closed or faulted actors cannot receive late transport input.
    #[must_use]
    pub fn is_alive(&self) -> bool {
        crate::lifetime::live_actors::with_live_incarnation(self.incarnation, |pin| {
            let state = pin.actor().actor_state.load(Ordering::Acquire);
            state != crate::internal::types::HewActorState::Stopping as i32
                && state != crate::internal::types::HewActorState::Stopped as i32
                && state != crate::internal::types::HewActorState::Crashed as i32
        })
        .unwrap_or(false)
    }

    /// The adapter owns any allocations it makes, including refused messages.
    #[must_use]
    pub fn deliver(&self, bytes: &[u8]) -> i32 {
        // SAFETY: the generated adapter reads only this borrowed slice and
        // admits through a non-reused identity, never a retained raw pointer.
        unsafe { (self.data)(self.token.as_usize(), bytes.as_ptr(), bytes.len()) }
    }

    /// Send the terminal event through the compiler's zero-field message adapter.
    #[must_use]
    pub fn closed(&self) -> i32 {
        // SAFETY: close adapters accept an empty borrowed input.
        unsafe { (self.close)(self.token.as_usize(), std::ptr::null(), 0) }
    }
}

/// Fully close a TCP *connection* handle: remove its slot, complete any
/// waiting operation with `ECANCELED`, and `shutdown(Both)` the socket.
/// Returns `true` if a connection was present and removed, `false` if
/// `handle` is not a live connection.
///
/// This is the shared connection-close body used by [`hew_tcp_close`] (its
/// connection branch) and by the clone-failure early-returns in
/// `hew_tcp_stream_from_conn`. Factoring it here keeps a single close path so a
/// *consumed* connection is released on every return path of the stream bridge,
/// not only on full success.
///
/// Unlike [`tcp_release_conn`] (remove-without-shutdown, which keeps the socket
/// alive for the two clones the success path just made) this fully tears the
/// connection down. On the clone-failure paths there is no surviving clone that
/// shares this fd — either no clone was made (first-clone failure) or the one
/// live clone (`read_stream` on second-clone failure) is a distinct dup'd fd
/// that RAII-drops independently — so `shutdown(Both)` here is safe and closes
/// exactly the original fd.
pub(crate) fn tcp_full_close_conn(handle: c_int) -> bool {
    tcp_close_unowned_conn(handle)
}

/// `Connection.finish`: send FIN to the peer with `shutdown(Write)` while the
/// read side stays open, so the peer sees EOF and the local reads still drain.
///
/// Returns 0 on success, -1 if the handle is not a live connection or the
/// shutdown failed (the errno is recorded for the caller).
#[no_mangle]
pub extern "C" fn hew_tcp_shutdown_write(conn: c_int) -> c_int {
    let Some(slot) = tcp_slot(conn) else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_shutdown_write: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    let Some(stream) = slot.stream() else {
        hew_cabi::sink::set_last_error_with_errno(
            "hew_tcp_shutdown_write: invalid connection handle".into(),
            9, // EBADF: Bad file descriptor
        );
        return -1;
    };
    match stream.shutdown(Shutdown::Write) {
        Ok(()) => 0,
        Err(error) => {
            hew_cabi::sink::set_last_error_with_errno(
                format!("hew_tcp_shutdown_write: {error}"),
                error.raw_os_error().unwrap_or(0),
            );
            -1
        }
    }
}

/// Close either a TCP connection handle or listener handle.
///
/// Returns 0 on success, -1 if handle is unknown.
#[no_mangle]
pub extern "C" fn hew_tcp_close(handle: c_int) -> c_int {
    if tcp_full_close_conn(handle) {
        return 0;
    }
    // Otherwise it may be a listener handle.
    if tcp_slot(handle).is_some_and(|slot| slot.listener().is_some())
        && crate::reactor::unregister(handle).is_some()
    {
        return 0;
    }
    -1
}

/// Turn a listener into the stream of the connections it accepts. The stream
/// takes the listener on every path and closes it when the stream closes;
/// null, after closing whatever the handle named, for a non-listener handle.
#[no_mangle]
pub extern "C" fn hew_tcp_incoming(listener: c_int) -> *mut crate::stream::HewStreamPair {
    if tcp_slot(listener).is_none_or(|slot| slot.listener().is_none()) {
        let _ = hew_tcp_close(listener);
        return std::ptr::null_mut();
    }
    crate::stream::incoming_stream(listener)
}

/// Close a TCP listener handle.
///
/// This listener-typed shim keeps the stdlib surface method type-safe while
/// reusing the shared TCP close implementation.
#[no_mangle]
pub extern "C" fn hew_tcp_listener_close(listener: c_int) -> c_int {
    hew_tcp_close(listener)
}

/// Check whether a listener handle is valid (positive).
///
/// Returns `true` for positive handles, `false` for error values (≤ 0).
/// Used by `try_listen` to distinguish success from failure without panicking.
#[no_mangle]
pub extern "C" fn hew_listener_is_valid(handle: c_int) -> bool {
    handle > 0
}

/// Check whether a connection handle is valid (positive).
///
/// Returns `true` for positive handles, `false` for error values (≤ 0).
/// Used by `try_connect` to distinguish success from failure without panicking.
#[no_mangle]
pub extern "C" fn hew_connection_is_valid(handle: c_int) -> bool {
    handle > 0
}

// ===========================================================================
// Unix domain socket transport
// ===========================================================================

#[cfg(unix)]
mod unix_transport {
    use super::{
        accept_with_optional_timeout, c_char, c_int, c_void, framed_recv, framed_send, CStr,
        ConnLookupError, Domain, HewTransport, HewTransportOps, SockAddr, Socket, SocketSlots,
        Type, HEW_CONN_INVALID,
    };

    /// Internal state for the Unix domain socket transport.
    struct UnixTransport {
        listen_sock: Option<Socket>,
        path: Option<String>,
        slots: SocketSlots,
    }

    impl UnixTransport {
        fn new() -> Self {
            Self {
                listen_sock: None,
                path: None,
                slots: SocketSlots::new("unix"),
            }
        }
    }

    impl Drop for UnixTransport {
        fn drop(&mut self) {
            drop(self.listen_sock.take());
            if let Some(ref path) = self.path {
                let _ = std::fs::remove_file(path);
            }
        }
    }

    // ---- Unix vtable callbacks -------------------------------------------------

    unsafe extern "C" fn unix_connect(impl_ptr: *mut c_void, address: *const c_char) -> c_int {
        cabi_guard!(impl_ptr.is_null() || address.is_null(), HEW_CONN_INVALID);
        // SAFETY: caller guarantees address is a valid C string.
        let Ok(addr_str) = unsafe { CStr::from_ptr(address) }.to_str() else {
            return HEW_CONN_INVALID;
        };

        let Ok(socket) = Socket::new(Domain::UNIX, Type::STREAM, None) else {
            return HEW_CONN_INVALID;
        };
        let Ok(sock_addr) = SockAddr::unix(addr_str) else {
            return HEW_CONN_INVALID;
        };
        if socket.connect(&sock_addr).is_err() {
            return HEW_CONN_INVALID;
        }

        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &*impl_ptr.cast::<UnixTransport>() };
        ut.slots.store_conn(socket)
    }

    unsafe extern "C" fn unix_listen(impl_ptr: *mut c_void, address: *const c_char) -> c_int {
        cabi_guard!(impl_ptr.is_null() || address.is_null(), -1);
        // SAFETY: caller guarantees address is a valid C string.
        let Ok(addr_str) = unsafe { CStr::from_ptr(address) }.to_str() else {
            return -1;
        };

        // Remove existing socket file.
        let _ = std::fs::remove_file(addr_str);

        let Ok(socket) = Socket::new(Domain::UNIX, Type::STREAM, None) else {
            return -1;
        };
        let Ok(sock_addr) = SockAddr::unix(addr_str) else {
            return -1;
        };
        if socket.bind(&sock_addr).is_err() {
            return -1;
        }
        if socket.listen(128).is_err() {
            return -1;
        }

        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &mut *impl_ptr.cast::<UnixTransport>() };
        ut.listen_sock = Some(socket);
        ut.path = Some(addr_str.to_owned());
        0
    }

    unsafe extern "C" fn unix_accept(impl_ptr: *mut c_void, timeout_ms: c_int) -> c_int {
        cabi_guard!(impl_ptr.is_null(), HEW_CONN_INVALID);
        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &*impl_ptr.cast::<UnixTransport>() };
        let Some(listen_sock) = &ut.listen_sock else {
            return HEW_CONN_INVALID;
        };

        match accept_with_optional_timeout(listen_sock, timeout_ms) {
            Some((conn, true)) => {
                let _ = conn.set_nonblocking(false);
                ut.slots.store_conn(conn)
            }
            Some((conn, false)) => ut.slots.store_conn(conn),
            None => HEW_CONN_INVALID,
        }
    }

    unsafe extern "C" fn unix_send(
        impl_ptr: *mut c_void,
        conn: c_int,
        data: *const c_void,
        len: usize,
    ) -> c_int {
        cabi_guard!(
            impl_ptr.is_null() || data.is_null() || len > isize::MAX as usize,
            -1
        );
        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &*impl_ptr.cast::<UnixTransport>() };
        let sock = match ut.slots.get_conn(conn) {
            Ok(Some(sock)) => sock,
            Ok(None) | Err(ConnLookupError::Poisoned { .. }) => return -1,
        };
        let slice = if len == 0 {
            &[]
        } else {
            // SAFETY: data is valid for `len` bytes per caller contract.
            unsafe { std::slice::from_raw_parts(data.cast::<u8>(), len) }
        };
        framed_send(&sock, slice)
    }

    unsafe extern "C" fn unix_recv(
        impl_ptr: *mut c_void,
        conn: c_int,
        buf: *mut c_void,
        buf_size: usize,
    ) -> c_int {
        cabi_guard!(
            impl_ptr.is_null() || buf.is_null() || buf_size > isize::MAX as usize,
            -1
        );
        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &*impl_ptr.cast::<UnixTransport>() };
        let sock = match ut.slots.get_conn(conn) {
            Ok(Some(sock)) => sock,
            Ok(None) | Err(ConnLookupError::Poisoned { .. }) => return -1,
        };
        let slice = if buf_size == 0 {
            &mut []
        } else {
            // SAFETY: buf is valid for buf_size bytes per caller contract.
            unsafe { std::slice::from_raw_parts_mut(buf.cast::<u8>(), buf_size) }
        };
        framed_recv(&sock, slice)
    }

    unsafe extern "C" fn unix_close_conn(impl_ptr: *mut c_void, conn: c_int) {
        cabi_guard!(impl_ptr.is_null());
        // SAFETY: impl_ptr points to a valid UnixTransport.
        let ut = unsafe { &*impl_ptr.cast::<UnixTransport>() };
        ut.slots.remove_conn(conn);
    }

    unsafe extern "C" fn unix_destroy(impl_ptr: *mut c_void) {
        cabi_guard!(impl_ptr.is_null());
        // SAFETY: impl_ptr was created by Box::into_raw in hew_transport_unix_new.
        let _ = unsafe { Box::from_raw(impl_ptr.cast::<UnixTransport>()) }; // ALLOCATOR-PAIRING: GlobalAlloc
    }

    /// The Unix-socket arm of [`super::hew_transport_cancel_io`].
    pub(super) fn cancel_io(transport: &HewTransport) {
        if std::ptr::eq(transport.ops, &raw const UNIX_OPS) {
            // SAFETY: the Unix ops check guarantees the impl pointer is a
            // UnixTransport, and the caller checked it non-null.
            unsafe { &*transport.r#impl.cast::<UnixTransport>() }
                .slots
                .cancel_all();
        }
    }

    static UNIX_OPS: HewTransportOps = HewTransportOps {
        connect: Some(unix_connect),
        listen: Some(unix_listen),
        accept: Some(unix_accept),
        send: Some(unix_send),
        recv: Some(unix_recv),
        close_conn: Some(unix_close_conn),
        destroy: Some(unix_destroy),
    };

    /// Create a new Unix domain socket transport.
    ///
    /// # Safety
    ///
    /// The returned pointer must be freed by calling the transport's `destroy` op.
    #[no_mangle]
    pub unsafe extern "C" fn hew_transport_unix_new() -> *mut HewTransport {
        let ut = Box::new(UnixTransport::new());
        let transport = Box::new(HewTransport {
            ops: &raw const UNIX_OPS,
            r#impl: Box::into_raw(ut).cast::<c_void>(), // ALLOCATOR-PAIRING: GlobalAlloc
        });
        Box::into_raw(transport) // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

#[cfg(not(unix))]
mod unix_transport {
    use super::HewTransport;

    /// Stub for non-Unix platforms.
    #[no_mangle]
    pub unsafe extern "C" fn hew_transport_unix_new() -> *mut HewTransport {
        std::ptr::null_mut()
    }
}

#[cfg(test)]
mod attempt_deadline_tests {
    use super::*;

    #[test]
    fn admission_socket_timeouts_do_not_escape_into_established_io() {
        let socket = Socket::new(Domain::IPV4, Type::STREAM, Some(Protocol::TCP)).unwrap();
        with_connection_attempt_deadline(|| {
            attempt_socket_timeout(&socket, true).unwrap();
            attempt_socket_timeout(&socket, false).unwrap();
        });
        assert!(socket.read_timeout().unwrap().is_some());
        assert!(socket.write_timeout().unwrap().is_some());
        attempt_socket_timeout(&socket, true).unwrap();
        attempt_socket_timeout(&socket, false).unwrap();
        assert_eq!(socket.read_timeout().unwrap(), None);
        assert_eq!(socket.write_timeout().unwrap(), None);
    }

    #[test]
    fn wave4a_oversized_and_zero_lengths_fail_closed() {
        // SAFETY: tests bounded/null/oversized guards through the live TCP transport implementation.
        unsafe {
            let t = hew_transport_tcp_new();
            assert!(!t.is_null());
            let impl_ptr = (*t).r#impl;
            let byte = 0_u8;
            let mut slot = 0_u8;
            assert_eq!(tcp_send(impl_ptr, -1, (&raw const byte).cast(), 0), -1);
            assert_eq!(
                tcp_send(
                    impl_ptr,
                    -1,
                    (&raw const byte).cast(),
                    isize::MAX as usize + 1
                ),
                -1
            );
            assert_eq!(tcp_recv(impl_ptr, -1, (&raw mut slot).cast(), 0), -1);
            assert_eq!(
                tcp_recv(
                    impl_ptr,
                    -1,
                    (&raw mut slot).cast(),
                    isize::MAX as usize + 1
                ),
                -1
            );
            if let Some(destroy) = (*(*t).ops).destroy {
                destroy(impl_ptr);
            }
            let _ = Box::from_raw(t);
        }
    }
}
