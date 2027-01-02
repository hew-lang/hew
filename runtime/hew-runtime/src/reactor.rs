// native-only: the reactor uses a platform readiness poller and an OS thread,
// neither available on WASM. The WASM build fails closed through the type
// checker's `WasmUnsupportedFeature::TcpNetworking` gate.
//! The I/O reactor: one thread that reports readiness and drives the timer
//! wheel.
//!
//! Every waitable handle lives in one slot table keyed by its handle, a
//! monotonic number the runtime never reuses while the slot lives. A slot owns
//! its OS object, so a descriptor stays open while any operation still holds
//! the slot, and the reactor never names a descriptor number.
//!
//! An operation runs its syscall on the waiting task's worker. It tries first
//! and registers only when the syscall would block: it stores itself as the
//! slot's reader or writer and arms one readiness report. Arming is one-shot on
//! every OS (`EPOLLONESHOT`, `EV_ONESHOT`, one `AFD_POLL`), so one arm gives at
//! most one wake, and the task re-arms after its next attempt would block. The
//! reactor thread only moves readiness to the waiting operation and wakes its
//! task; it performs no socket syscall. A spurious report costs one attempt
//! that meets `WouldBlock` again.
//!
//! The timer wheel has no thread of its own. The reactor's poll timeout is the
//! wheel's next deadline, and a timer inserted ahead of that deadline wakes the
//! reactor through the poller's wake source.

use rustc_hash::FxHashMap;
use std::collections::VecDeque;
use std::ffi::c_int;
use std::io;
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicI64, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, LazyLock, OnceLock};
use std::thread::JoinHandle;
use std::time::Duration;

use crate::async_io::{HewAsyncIo, IoFailure};
use crate::io_time::{Event, Poller, HEW_IO_ERROR, HEW_IO_HUP, HEW_IO_READ, HEW_IO_WRITE};
use crate::runtime_sync::InlineMutex;
use crate::timer_wheel::HewTimerWheel;

// ---------------------------------------------------------------------------
// Slots
// ---------------------------------------------------------------------------

/// Stop `listener` admitting connections and give its address back now.
///
/// A child process between fork and exec holds a copy of every descriptor, so
/// closing the program's own copy can leave the socket listening. On Linux a
/// read shutdown takes it out of the listening state wherever it is held. Its
/// result is ignored: other systems may refuse it on a listener.
pub fn stop_listening<'a>(listener: impl Into<socket2::SockRef<'a>>) {
    let _ = listener.into().shutdown(std::net::Shutdown::Read);
}

/// A listening socket until it stops admitting connections. Closing the socket
/// then, rather than with the last handle to it, refuses new clients and resets
/// the ones that nobody accepted, which would otherwise wait on a program that
/// is only finishing its work.
#[derive(Debug)]
pub struct Listener {
    socket: InlineMutex<Option<Arc<TcpListener>>>,
    /// Where it listened, which a handle still answers for afterwards.
    address: Option<SocketAddr>,
}

impl Listener {
    #[must_use]
    pub fn new(socket: TcpListener) -> Self {
        Self {
            address: socket.local_addr().ok(),
            socket: InlineMutex::new(Some(Arc::new(socket))),
        }
    }

    #[must_use]
    pub fn address(&self) -> Option<SocketAddr> {
        self.address
    }

    /// The socket, while it admits connections. An accept in progress keeps it
    /// open to the end of its call.
    #[must_use]
    pub fn socket(&self) -> Option<Arc<TcpListener>> {
        self.socket.lock().clone()
    }

    /// Refuse the clients that wait and any that come. An accept in progress
    /// can fail with an error of its own and finds `socket` empty afterwards.
    pub fn stop(&self) {
        if let Some(socket) = self.socket.lock().take() {
            stop_listening(&*socket);
        }
    }
}

/// Shared read/write timeouts for a TCP socket and every duplicated handle
/// (`hew_tcp_stream_from_conn` halves) referring to the same OS socket.
/// Non-negative values are milliseconds; negative values mean no timeout.
#[derive(Debug)]
pub(crate) struct SocketTimeouts {
    read_ms: AtomicI64,
    write_ms: AtomicI64,
}

impl SocketTimeouts {
    pub(crate) fn none() -> Arc<Self> {
        Arc::new(Self {
            read_ms: AtomicI64::new(-1),
            write_ms: AtomicI64::new(-1),
        })
    }

    pub(crate) fn get(&self, direction: Direction) -> Option<Duration> {
        let ms = match direction {
            Direction::Read => self.read_ms.load(Ordering::Acquire),
            Direction::Write => self.write_ms.load(Ordering::Acquire),
        };
        u64::try_from(ms).ok().map(Duration::from_millis)
    }

    fn set(&self, direction: Direction, timeout_ms: i64) {
        match direction {
            Direction::Read => self.read_ms.store(timeout_ms, Ordering::Release),
            Direction::Write => self.write_ms.store(timeout_ms, Ordering::Release),
        }
    }
}

/// The OS object a slot owns.
#[derive(Debug)]
pub(crate) enum IoObject {
    TcpStream(TcpStream, Arc<SocketTimeouts>),
    TcpListener(Listener),
    /// The parent's end of a child process pipe.
    #[cfg(unix)]
    Pipe(std::fs::File),
    #[cfg(windows)]
    Pipe(crate::process::windows_pipe::WindowsPipe),
    /// A child process's exit: readable, then at end of stream, once it has
    /// exited.
    #[cfg(unix)]
    ChildExit(crate::process::ExitWatch),
    /// The slot's own duplicate of a descriptor the program opened outside
    /// the runtime, with the interest selected by its owner. The slot never reads,
    /// writes or reconfigures it and closes only the duplicate, so the
    /// program's descriptor and any other watch of it keep their own
    /// registrations.
    #[cfg(unix)]
    Foreign(std::os::fd::OwnedFd, Direction),
    /// Standard input: descriptor 0 on Unix, which the slot never owns or
    /// closes. Its one slot lives outside the table; see [`stdin_slot`].
    Stdin,
}

/// Which waiter an operation occupies. A socket slot has at most one of each,
/// so one task can read a connection while another writes it; standard input
/// queues its readers instead.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Direction {
    Read,
    Write,
}

/// A slot's byte channel, borrowed for one attempt.
#[derive(Clone, Copy)]
pub(crate) enum ByteChannel<'a> {
    Tcp(&'a TcpStream),
    #[cfg(unix)]
    Pipe(&'a std::fs::File),
    #[cfg(windows)]
    Pipe(&'a crate::process::windows_pipe::WindowsPipe),
    /// A child's exit: no bytes, only end of stream once it has exited.
    #[cfg(unix)]
    Exit(&'a crate::process::ExitWatch),
}

impl ByteChannel<'_> {
    pub(crate) fn read(self, buffer: &mut [u8]) -> io::Result<usize> {
        use std::io::Read;
        match self {
            Self::Tcp(mut stream) => stream.read(buffer),
            #[cfg(unix)]
            Self::Pipe(mut pipe) => pipe.read(buffer),
            #[cfg(windows)]
            Self::Pipe(pipe) => pipe.read(buffer),
            #[cfg(unix)]
            Self::Exit(watch) => {
                if watch.exited() {
                    Ok(0)
                } else {
                    Err(io::ErrorKind::WouldBlock.into())
                }
            }
        }
    }

    pub(crate) fn write(self, data: &[u8]) -> io::Result<usize> {
        use std::io::Write;
        match self {
            Self::Tcp(mut stream) => stream.write(data),
            #[cfg(unix)]
            Self::Pipe(mut pipe) => pipe.write(data),
            #[cfg(windows)]
            Self::Pipe(_) => Err(io::ErrorKind::Unsupported.into()),
            #[cfg(unix)]
            Self::Exit(_) => Err(io::Error::from_raw_os_error(libc::EBADF)),
        }
    }

    pub(crate) fn is_tcp(self) -> bool {
        matches!(self, Self::Tcp(_))
    }
}

/// Whether the selected operation can make progress. Does not transfer data.
#[cfg(unix)]
pub(crate) fn fd_ready(fd: std::os::fd::RawFd, direction: Direction) -> bool {
    fd_ready_within(fd, direction, 0)
}

/// [`fd_ready`], waiting up to `timeout_ms` for it to become so.
#[cfg(unix)]
fn fd_ready_within(fd: std::os::fd::RawFd, direction: Direction, timeout_ms: c_int) -> bool {
    let mut poll = libc::pollfd {
        fd,
        events: match direction {
            Direction::Read => libc::POLLIN,
            Direction::Write => libc::POLLOUT,
        },
        revents: 0,
    };
    let deadline =
        std::time::Instant::now() + Duration::from_millis(timeout_ms.max(0).unsigned_abs().into());
    let mut left = timeout_ms;
    loop {
        // SAFETY: one live descriptor in a local array.
        let ready = unsafe { libc::poll(&raw mut poll, 1, left) };
        if ready >= 0 || io::Error::last_os_error().kind() != io::ErrorKind::Interrupted {
            // A poll failure supplies no readiness evidence. Descriptor errors
            // and hangups still count through the positive result.
            return ready > 0;
        }
        // Signals that keep arriving must not extend the wait.
        let remaining = deadline.saturating_duration_since(std::time::Instant::now());
        left = c_int::try_from(remaining.as_millis()).unwrap_or(c_int::MAX);
    }
}

/// Whether an accept on `listener` would not wait, or stops waiting within
/// `timeout_ms`. Accepts nothing.
#[cfg(unix)]
pub(crate) fn socket_readable(listener: &impl std::os::fd::AsRawFd, timeout_ms: c_int) -> bool {
    fd_ready_within(listener.as_raw_fd(), Direction::Read, timeout_ms)
}

/// Whether a write to `stream` would make progress or fail at once.
#[cfg(unix)]
pub(crate) fn writable(stream: &TcpStream) -> bool {
    use std::os::fd::AsRawFd;
    fd_ready(stream.as_raw_fd(), Direction::Write)
}

/// The Winsock `SOCKET` behind `socket`.
#[cfg(windows)]
#[allow(
    clippy::cast_possible_truncation,
    reason = "a SOCKET is pointer-sized; RawSocket only widens it to u64"
)]
fn raw_socket(socket: &impl std::os::windows::io::AsRawSocket) -> usize {
    socket.as_raw_socket() as usize
}

#[cfg(windows)]
pub(crate) fn socket_readable(
    listener: &impl std::os::windows::io::AsRawSocket,
    timeout_ms: c_int,
) -> bool {
    /// `POLLRDNORM`: data or a connection is pending.
    const POLL_READ_NORMAL: i16 = 0x0100;
    socket_ready(listener, POLL_READ_NORMAL, timeout_ms)
}

/// Whether a write to `stream` would make progress or fail at once.
#[cfg(windows)]
pub(crate) fn writable(stream: &TcpStream) -> bool {
    /// `POLLWRNORM`: the send buffer has room.
    const POLL_WRITE_NORMAL: i16 = 0x0010;
    socket_ready(stream, POLL_WRITE_NORMAL, 0)
}

#[cfg(windows)]
fn socket_ready(
    socket: &impl std::os::windows::io::AsRawSocket,
    events: i16,
    timeout_ms: c_int,
) -> bool {
    #[repr(C)]
    struct WsaPollFd {
        fd: usize,
        events: i16,
        revents: i16,
    }
    #[link(name = "ws2_32")]
    unsafe extern "system" {
        fn WSAPoll(fds: *mut WsaPollFd, count: u32, timeout: i32) -> i32;
    }
    let mut poll = WsaPollFd {
        fd: raw_socket(socket),
        events,
        revents: 0,
    };
    // SAFETY: one live socket in a local array.
    let ready = unsafe { WSAPoll(&raw mut poll, 1, timeout_ms) };
    // A `SOCKET_ERROR` (-1) result supplies no readiness evidence; fail closed.
    ready > 0
}

/// Switch a pipe end to non-blocking mode. The parent's end is its own open
/// file description, so the child's end keeps its mode.
#[cfg(unix)]
fn set_fd_nonblocking(pipe: &std::fs::File) -> io::Result<()> {
    use std::os::fd::AsRawFd;
    let fd = pipe.as_raw_fd();
    // SAFETY: fcntl on a live descriptor the slot owns.
    let flags = unsafe { libc::fcntl(fd, libc::F_GETFL) };
    if flags < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: as above.
    if unsafe { libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK) } < 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(())
}

#[derive(Default)]
struct SlotState {
    reader: Option<Arc<HewAsyncIo>>,
    writer: Option<Arc<HewAsyncIo>>,
    /// Standard input's readers; socket slots use `reader`.
    readers: Readers,
    /// The descriptor is in the epoll set (Linux); later arms modify it.
    #[cfg(unix)]
    added: bool,
    closed: bool,
    nonblocking: bool,
    /// Interest of the in-flight AFD poll or pipe read, zero when idle.
    #[cfg(windows)]
    armed: c_int,
}

/// Standard input's line reads in arrival order. The front holds the turn to
/// take input; the rest wait for it without attempting.
#[derive(Default)]
struct Readers {
    queue: VecDeque<Arc<HewAsyncIo>>,
    /// The front was woken and has not attempted since, so nothing arms
    /// readiness until it does.
    front_woken: bool,
}

impl SlotState {
    fn interest(&self) -> c_int {
        let mut interest = 0;
        if self.reader.is_some() || (!self.readers.queue.is_empty() && !self.readers.front_woken) {
            interest |= HEW_IO_READ;
        }
        if self.writer.is_some() {
            interest |= HEW_IO_WRITE;
        }
        interest
    }

    fn waiter(&mut self, direction: Direction) -> &mut Option<Arc<HewAsyncIo>> {
        match direction {
            Direction::Read => &mut self.reader,
            Direction::Write => &mut self.writer,
        }
    }
}

/// One waitable handle: its OS object and the operations waiting on it.
pub(crate) struct Slot {
    handle: c_int,
    object: IoObject,
    closed: AtomicBool,
    nonblocking: AtomicBool,
    /// A winning selection readiness watch observed this socket's read timeout.
    /// The immediately following receive consumes this flag instead of restarting
    /// the socket timeout.
    read_timed_out: AtomicBool,
    state: InlineMutex<SlotState>,
    /// The poll buffers the kernel writes while an AFD poll is in flight.
    /// Touched only under `state` while no poll is in flight, or by the
    /// reactor after it dequeued the completion.
    #[cfg(windows)]
    afd: std::cell::UnsafeCell<crate::io_time::AfdPoll>,
}

// SAFETY: the AFD buffers are accessed only under the protocol described on
// the field; every other field is Send + Sync.
#[cfg(windows)]
unsafe impl Send for Slot {}
// SAFETY: as above.
#[cfg(windows)]
unsafe impl Sync for Slot {}

impl std::fmt::Debug for Slot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Slot")
            .field("handle", &self.handle)
            .field("object", &self.object)
            .finish_non_exhaustive()
    }
}

/// Operations stored as a reader or writer, including those the reactor has
/// taken but not yet woken, that the process root did not start. The program's
/// work probe reads this: a root's wait is its own, and the root resumes on
/// its own thread.
static WAITERS: AtomicUsize = AtomicUsize::new(0);
/// The same count for the process root's own waits.
static ROOT_WAITERS: AtomicUsize = AtomicUsize::new(0);

fn waiters_of(operation: &HewAsyncIo) -> &'static AtomicUsize {
    if operation.started_by_root() {
        &ROOT_WAITERS
    } else {
        &WAITERS
    }
}

fn waiter_added(operation: &HewAsyncIo) {
    waiters_of(operation).fetch_add(1, Ordering::SeqCst);
    crate::observe::record_reactor_registration();
}

fn waiter_removed(operation: &HewAsyncIo) {
    waiters_of(operation).fetch_sub(1, Ordering::SeqCst);
    crate::observe::record_reactor_unregistration(1);
    crate::program_end::idle_edge_if_parked();
}

fn busy() -> IoFailure {
    IoFailure::from_io(
        "I/O handle already has pending I/O",
        &io::Error::from_raw_os_error(libc::EBUSY),
    )
}

pub(crate) fn cancelled_failure(operation: &str) -> IoFailure {
    IoFailure::from_io(
        operation,
        &io::Error::from_raw_os_error(crate::stream_error::CANCELLED_ERRNO),
    )
}

impl Slot {
    pub(crate) fn mark_read_timed_out(&self) {
        self.read_timed_out.store(true, Ordering::SeqCst);
    }

    pub(crate) fn take_read_timed_out(&self) -> bool {
        self.read_timed_out.swap(false, Ordering::SeqCst)
    }

    pub(crate) fn stream(&self) -> Option<&TcpStream> {
        match &self.object {
            IoObject::TcpStream(stream, _) => Some(stream),
            _ => None,
        }
    }

    pub(crate) fn timeouts(&self) -> Option<&Arc<SocketTimeouts>> {
        match &self.object {
            IoObject::TcpStream(_, timeouts) => Some(timeouts),
            _ => None,
        }
    }

    pub(crate) fn listener(&self) -> Option<&Listener> {
        match &self.object {
            IoObject::TcpListener(listener) => Some(listener),
            _ => None,
        }
    }

    /// The byte channel a read or write operation moves data through: a
    /// connection or a child process pipe.
    pub(crate) fn bytes(&self) -> Option<ByteChannel<'_>> {
        match &self.object {
            IoObject::TcpStream(stream, _) => Some(ByteChannel::Tcp(stream)),
            IoObject::Pipe(pipe) => Some(ByteChannel::Pipe(pipe)),
            #[cfg(unix)]
            IoObject::ChildExit(watch) => Some(ByteChannel::Exit(watch)),
            #[cfg(unix)]
            IoObject::Foreign(..) => None,
            IoObject::TcpListener(_) | IoObject::Stdin => None,
        }
    }

    /// The operation a stream selection observes for this slot.
    #[cfg_attr(
        not(unix),
        allow(
            clippy::unused_self,
            reason = "all current Windows slot types watch reads"
        )
    )]
    pub(crate) fn watch_direction(&self) -> Direction {
        #[cfg(unix)]
        if let IoObject::Foreign(_, direction) = self.object {
            return direction;
        }
        Direction::Read
    }

    /// Whether the watched operation would make progress, including pending
    /// terminal conditions. Leaves the descriptor untouched.
    pub(crate) fn watch_ready(&self) -> bool {
        match &self.object {
            // Even MSG_PEEK can consume a pending reset. A losing select
            // must leave both data and errors for the winning receive.
            IoObject::TcpStream(stream, _) => socket_readable(stream, 0),
            IoObject::TcpListener(listener) => listener
                .socket()
                .is_none_or(|socket| socket_readable(&*socket, 0)),
            #[cfg(unix)]
            IoObject::Pipe(pipe) => {
                use std::os::fd::AsRawFd;
                fd_ready(pipe.as_raw_fd(), Direction::Read)
            }
            #[cfg(windows)]
            IoObject::Pipe(pipe) => pipe.readable(),
            #[cfg(unix)]
            IoObject::ChildExit(watch) => watch.exited(),
            #[cfg(unix)]
            IoObject::Foreign(fd, direction) => {
                use std::os::fd::AsRawFd;
                fd_ready(fd.as_raw_fd(), *direction)
            }
            IoObject::Stdin => true,
        }
    }

    pub(crate) fn is_stdin(&self) -> bool {
        matches!(self.object, IoObject::Stdin)
    }

    /// What the slot holds, as its failures name it.
    pub(crate) fn describe(&self) -> &'static str {
        match self.object {
            IoObject::TcpStream(..) => "TCP connection",
            IoObject::TcpListener(_) => "TCP listener",
            IoObject::Pipe(_) => "process pipe",
            #[cfg(unix)]
            IoObject::ChildExit(_) => "process exit watch",
            #[cfg(unix)]
            IoObject::Foreign(..) => "descriptor watch",
            IoObject::Stdin => "standard input",
        }
    }

    /// Whether another operation already waits in `direction`.
    pub(crate) fn has_waiter(&self, direction: Direction) -> bool {
        self.state.lock().waiter(direction).is_some()
    }

    pub(crate) fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    /// The socket's timeout for waits in `direction`. All handles duplicated
    /// from the same connection share one [`SocketTimeouts`] record updated
    /// exclusively through [`Self::set_timeout`], avoiding a `getsockopt`
    /// syscall on every read and write.
    pub(crate) fn timeout(&self, direction: Direction) -> Option<Duration> {
        self.timeouts()?.get(direction)
    }

    /// Update the socket timeout in `direction`, applying the OS socket option
    /// and recording the accepted value in the shared [`SocketTimeouts`].
    pub(crate) fn set_timeout(&self, direction: Direction, timeout_ms: c_int) -> io::Result<()> {
        let IoObject::TcpStream(stream, timeouts) = &self.object else {
            return Err(io::Error::from_raw_os_error(libc::EBADF));
        };
        let timeout = if timeout_ms < 0 {
            None
        } else {
            Some(Duration::from_millis(
                u64::try_from(timeout_ms)
                    .map_err(|_| io::Error::from_raw_os_error(libc::EINVAL))?,
            ))
        };
        match direction {
            Direction::Read => stream.set_read_timeout(timeout)?,
            Direction::Write => stream.set_write_timeout(timeout)?,
        }
        timeouts.set(
            direction,
            if timeout_ms < 0 {
                -1
            } else {
                i64::from(timeout_ms)
            },
        );
        Ok(())
    }

    /// Switch the socket to non-blocking mode at its first waiting operation.
    pub(crate) fn ensure_nonblocking(&self) -> io::Result<()> {
        if self.nonblocking.load(Ordering::Acquire) {
            return Ok(());
        }
        let mut state = self.state.lock();
        if !state.nonblocking {
            match &self.object {
                IoObject::TcpStream(stream, _) => stream.set_nonblocking(true)?,
                IoObject::TcpListener(listener) => {
                    if let Some(socket) = listener.socket() {
                        socket.set_nonblocking(true)?;
                    }
                }
                #[cfg(unix)]
                IoObject::Pipe(pipe) => set_fd_nonblocking(pipe)?,
                #[cfg(windows)]
                IoObject::Pipe(_) => {}
                // Descriptor 0's open file description is shared with the
                // terminal and parent shell; its reads are gated on `poll`.
                // An exit watch is never read.
                IoObject::Stdin => {}
                #[cfg(unix)]
                IoObject::ChildExit(_) => {}
                // Another owner's descriptor keeps its mode; it is only watched.
                #[cfg(unix)]
                IoObject::Foreign(..) => {}
            }
            state.nonblocking = true;
            self.nonblocking.store(true, Ordering::Release);
        }
        Ok(())
    }

    #[cfg(unix)]
    fn fd(&self) -> std::os::fd::RawFd {
        use std::os::fd::AsRawFd;
        match &self.object {
            IoObject::TcpStream(stream, _) => stream.as_raw_fd(),
            // `arm` and `stop_reports` hold the slot lock, under which it stops.
            IoObject::TcpListener(listener) => {
                listener.socket().map_or(-1, |socket| socket.as_raw_fd())
            }
            IoObject::Pipe(pipe) => pipe.as_raw_fd(),
            IoObject::ChildExit(watch) => watch.fd(),
            IoObject::Foreign(fd, _) => fd.as_raw_fd(),
            IoObject::Stdin => libc::STDIN_FILENO,
        }
    }

    /// Store `operation` as this slot's waiter for `direction` and arm one
    /// readiness report. The waiter and the arm share the slot lock with the
    /// reactor's hand-off, so a report can never find the slot half-armed.
    pub(crate) fn wait(
        self: &Arc<Self>,
        direction: Direction,
        operation: &Arc<HewAsyncIo>,
    ) -> Result<bool, IoFailure> {
        let poller = poller().map_err(|error| IoFailure::from_io("start I/O reactor", &error))?;
        if !ensure_reactor_started() {
            return Err(IoFailure::from_io(
                "start I/O reactor",
                &io::Error::other("reactor unavailable"),
            ));
        }
        let mut state = self.state.lock();
        if state.closed {
            return Err(cancelled_failure("wait on closed I/O handle"));
        }
        if self.listener().is_some() && listener_admission_closed() {
            return Err(IoFailure::shutting_down("accept"));
        }
        // Completion publishes the terminal operation state before withdrawing
        // from this slot. Checking it under the slot lock closes the only gap
        // where a deadline could finish after the syscall attempt but before
        // waiter publication.
        if !operation.is_pending() {
            return Ok(false);
        }
        if self.is_stdin() {
            // Only the turn holder waits here; it keeps its place at the front.
            if state.readers.queue.is_empty() {
                state.readers.queue.push_back(Arc::clone(operation));
                waiter_added(operation);
            }
            state.readers.front_woken = false;
            // An arm failure completes the reader, and `forget` passes its turn.
            return self
                .arm(poller, &mut state)
                .map_err(|error| IoFailure::from_io("arm standard input readiness", &error))
                .map(|()| true);
        }
        match state.waiter(direction) {
            Some(current) if !Arc::ptr_eq(current, operation) => return Err(busy()),
            Some(_) => {}
            slot @ None => {
                *slot = Some(Arc::clone(operation));
                waiter_added(operation);
            }
        }
        if let Err(error) = self.arm(poller, &mut state) {
            if let Some(waiter) = state.waiter(direction).take() {
                waiter_removed(&waiter);
            }
            return Err(IoFailure::from_io("arm I/O readiness", &error));
        }
        Ok(true)
    }

    #[cfg(unix)]
    fn arm(self: &Arc<Self>, poller: &Poller, state: &mut SlotState) -> io::Result<()> {
        let interest = state.interest();
        if interest == 0 {
            return Ok(());
        }
        poller.arm(
            self.fd(),
            u64::from(self.handle.unsigned_abs()),
            interest,
            state.added,
        )?;
        state.added = true;
        Ok(())
    }

    #[cfg(windows)]
    fn arm(self: &Arc<Self>, poller: &Poller, state: &mut SlotState) -> io::Result<()> {
        if self.is_stdin() {
            // The reader thread reports readiness through `report_stdin_ready`.
            // Its fallible startup runs before the stdin and slot locks.
            return Ok(());
        }
        let interest = state.interest();
        if interest == 0 || state.armed & interest == interest {
            return Ok(());
        }
        if let IoObject::Pipe(pipe) = &self.object {
            let context = Arc::into_raw(Arc::clone(self)) as usize;
            WINDOWS_IO_IN_FLIGHT.fetch_add(1, Ordering::SeqCst);
            match pipe.arm(poller, context) {
                Ok(()) => {
                    state.armed = interest;
                    return Ok(());
                }
                Err(error) => {
                    WINDOWS_IO_IN_FLIGHT.fetch_sub(1, Ordering::SeqCst);
                    // SAFETY: no completion retained this context after the failed arm.
                    drop(unsafe { Arc::from_raw(context as *const Self) });
                    return Err(error);
                }
            }
        }
        if state.armed != 0 {
            // The in-flight poll lacks a direction. Cancel it; its completion
            // re-arms with the interest the waiters then hold.
            // SAFETY: a poll is in flight on these buffers.
            unsafe { poller.cancel(self.afd.get()) };
            return Ok(());
        }
        let context = Arc::into_raw(Arc::clone(self)) as usize;
        WINDOWS_IO_IN_FLIGHT.fetch_add(1, Ordering::SeqCst);
        // SAFETY: no poll is in flight; the retained slot keeps the buffers
        // live until the reactor dequeues this completion.
        match unsafe { poller.arm(self.afd.get(), interest, context) } {
            Ok(()) => {
                state.armed = interest;
                Ok(())
            }
            Err(error) => {
                WINDOWS_IO_IN_FLIGHT.fetch_sub(1, Ordering::SeqCst);
                // SAFETY: the failed arm did not retain the context.
                drop(unsafe { Arc::from_raw(context as *const Self) });
                Err(error)
            }
        }
    }

    /// Whether a standard-input read may take input now: no reader is queued
    /// or it holds the turn. Otherwise it joins the back of the queue.
    pub(crate) fn take_turn(&self, operation: &Arc<HewAsyncIo>) -> bool {
        let mut state = self.state.lock();
        if !operation.is_pending() {
            return false;
        }
        match state.readers.queue.front() {
            None => true,
            Some(front) if Arc::ptr_eq(front, operation) => {
                state.readers.front_woken = false;
                true
            }
            Some(_) => {
                if !state
                    .readers
                    .queue
                    .iter()
                    .any(|queued| Arc::ptr_eq(queued, operation))
                {
                    state.readers.queue.push_back(Arc::clone(operation));
                    waiter_added(operation);
                }
                false
            }
        }
    }

    /// Withdraw `operation` if it is still a waiter. Completion, cancellation
    /// and deadline expiry all end here; a later report finds no waiter. A
    /// standard-input reader leaving the front passes the turn to the next,
    /// which attempts at once: input it needs may already be buffered.
    pub(crate) fn forget(&self, operation: &HewAsyncIo) {
        let mut next = None;
        let removed = {
            let mut state = self.state.lock();
            let mut removed: [Option<Arc<HewAsyncIo>>; 3] = [None, None, None];
            let mut count = 0;
            if let Some(index) = state
                .readers
                .queue
                .iter()
                .position(|queued| std::ptr::eq(Arc::as_ptr(queued), operation))
            {
                removed[count] = state.readers.queue.remove(index);
                count += 1;
                if index == 0 {
                    next = state.readers.queue.front().cloned();
                    state.readers.front_woken = next.is_some();
                }
            }
            for direction in [Direction::Read, Direction::Write] {
                let slot = state.waiter(direction);
                if slot
                    .as_ref()
                    .is_some_and(|current| std::ptr::eq(Arc::as_ptr(current), operation))
                {
                    removed[count] = slot.take();
                    count += 1;
                }
            }
            removed
        };
        for waiter in removed.iter().flatten() {
            waiter_removed(waiter);
        }
        drop(removed);
        if let Some(next) = next {
            next.signal_ready();
        }
    }

    /// Hand a readiness report to the waiters it can unblock and re-arm for
    /// any waiter it cannot. Runs on the reactor thread.
    fn fire(self: &Arc<Self>, events: c_int) {
        let (ready, turn) = {
            let mut state = self.state.lock();
            #[cfg(windows)]
            {
                state.armed = 0;
            }
            let mut ready: [Option<Arc<HewAsyncIo>>; 2] = [None, None];
            let mut count = 0;
            let mut push_ready = |op: Option<Arc<HewAsyncIo>>| {
                if let Some(op) = op {
                    ready[count] = Some(op);
                    count += 1;
                }
            };
            let mut turn = None;
            if events & (HEW_IO_READ | HEW_IO_HUP | HEW_IO_ERROR) != 0 {
                push_ready(state.reader.take());
                // The front reader stays queued; it leaves when it completes.
                if !state.readers.front_woken {
                    turn = state.readers.queue.front().cloned();
                    state.readers.front_woken = turn.is_some();
                }
            }
            if events & (HEW_IO_WRITE | HEW_IO_HUP | HEW_IO_ERROR) != 0 {
                push_ready(state.writer.take());
            }
            if !state.closed && state.interest() != 0 {
                if let Ok(poller) = poller() {
                    if let Err(error) = self.arm(poller, &mut state) {
                        // Nothing can report readiness for the remaining
                        // waiter now; wake it so its attempt reports the fault.
                        eprintln!("hew: re-arm I/O readiness failed: {error}");
                        push_ready(state.reader.take());
                        push_ready(state.writer.take());
                    }
                }
            }
            (ready, turn)
        };
        for operation in ready.iter().flatten().chain(&turn) {
            crate::observe::record_reactor_ready_event();
            operation.signal_ready();
        }
        for operation in ready.iter().flatten() {
            waiter_removed(operation);
        }
    }

    /// Mark the slot closed and complete its waiters with `ECANCELED`. The OS
    /// object closes when the last operation holding the slot releases it.
    fn close(&self) {
        let waiters = {
            let mut state = self.state.lock();
            state.closed = true;
            self.closed.store(true, Ordering::Release);
            self.stop_reports(&mut state);
            if let Some(listener) = self.listener() {
                listener.stop();
            }
            [state.reader.take(), state.writer.take()]
        };
        for operation in waiters.into_iter().flatten() {
            operation.complete(Err(cancelled_failure("I/O handle closed while waiting")));
            waiter_removed(&operation);
        }
    }

    /// Withdraw the slot's object from the reactor.
    fn stop_reports(&self, state: &mut SlotState) {
        #[cfg(unix)]
        if state.added {
            if let Ok(poller) = poller() {
                poller.remove(self.fd());
            }
            state.added = false;
        }
        #[cfg(windows)]
        if state.armed != 0 {
            if let IoObject::Pipe(pipe) = &self.object {
                pipe.cancel();
            } else if let Ok(poller) = poller() {
                // SAFETY: a poll is in flight on these buffers.
                unsafe { poller.cancel(self.afd.get()) };
            }
        }
    }

    /// Shutdown closed listener admission: end the accept that waits here and
    /// close the listening socket.
    fn close_admission(&self, listener: &Listener) {
        let waiter = {
            let mut state = self.state.lock();
            if !state.closed {
                self.stop_reports(&mut state);
                listener.stop();
            }
            // Taken, so that a report already under way doesn't arm the slot
            // for it again.
            state.reader.take()
        };
        if let Some(operation) = waiter {
            operation.complete(Err(IoFailure::shutting_down("accept")));
            waiter_removed(&operation);
        }
    }

    fn take_waiters(&self) -> Vec<Arc<HewAsyncIo>> {
        let mut state = self.state.lock();
        state.readers.front_woken = false;
        let mut waiters: Vec<_> = state.readers.queue.drain(..).collect();
        waiters.extend(state.reader.take());
        waiters.extend(state.writer.take());
        waiters
    }
}

// ---------------------------------------------------------------------------
// The slot table
// ---------------------------------------------------------------------------

const SHARDS: usize = 64;

/// One cache-line-aligned shard of the handle-to-slot table.
#[repr(align(64))]
struct TableShard(InlineMutex<FxHashMap<c_int, Arc<Slot>>>);

/// Handle to slot, sharded so operations on different handles never share a
/// lock or cache line. A shard lock is held only to clone or move a slot reference.
struct Table {
    shards: [TableShard; SHARDS],
}

static TABLE: LazyLock<Table> = LazyLock::new(|| Table {
    shards: std::array::from_fn(|_| TableShard(InlineMutex::new(FxHashMap::default()))),
});
static NEXT_HANDLE: AtomicI32 = AtomicI32::new(1);

fn shard(handle: c_int) -> &'static InlineMutex<FxHashMap<c_int, Arc<Slot>>> {
    &TABLE.shards[handle.unsigned_abs() as usize % SHARDS].0
}

/// Give `object` a slot and return its handle. Handles count up and wrap to 1
/// past `i32::MAX`, skipping any still in use.
pub(crate) fn register(object: IoObject) -> c_int {
    let mut object = Some(object);
    loop {
        let handle = NEXT_HANDLE
            .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |next| {
                Some(if next == i32::MAX { 1 } else { next + 1 })
            })
            .expect("handle update always succeeds");
        let mut shard = shard(handle).lock();
        if let std::collections::hash_map::Entry::Vacant(entry) = shard.entry(handle) {
            crate::observe::record_io_handle_opened();
            let slot = Arc::new(new_slot(
                handle,
                object.take().expect("object is placed once"),
            ));
            entry.insert(Arc::clone(&slot));
            drop(shard);
            if let Some(listener) = slot.listener() {
                // Shutdown closes the gate before it looks for listeners.
                if listener_admission_closed() {
                    slot.close_admission(listener);
                }
            }
            return handle;
        }
    }
}

fn new_slot(handle: c_int, object: IoObject) -> Slot {
    #[cfg(windows)]
    let afd = {
        let socket = match &object {
            IoObject::TcpStream(stream, _) => raw_socket(stream),
            IoObject::TcpListener(listener) => listener
                .socket()
                .map_or(usize::MAX, |socket| raw_socket(&*socket)),
            // Never armed through AFD.
            IoObject::Stdin | IoObject::Pipe(_) => usize::MAX,
        };
        std::cell::UnsafeCell::new(crate::io_time::AfdPoll::new(socket))
    };
    Slot {
        handle,
        object,
        closed: AtomicBool::new(false),
        nonblocking: AtomicBool::new(false),
        read_timed_out: AtomicBool::new(false),
        state: InlineMutex::new(SlotState::default()),
        #[cfg(windows)]
        afd,
    }
}

/// Standard input's handle. `register` never mints it.
const STDIN_HANDLE: c_int = 0;

/// Standard input's slot. It is never closed, so it serves every runtime
/// generation; it is not a program-owned handle and stays out of the table
/// and the leak count.
static STDIN_SLOT: OnceLock<Arc<Slot>> = OnceLock::new();

pub(crate) fn stdin_slot() -> Arc<Slot> {
    Arc::clone(STDIN_SLOT.get_or_init(|| Arc::new(new_slot(STDIN_HANDLE, IoObject::Stdin))))
}

/// Hand new standard input to its waiter. The Windows reader thread is the
/// readiness source for its slot; on every platform, `hew_stdin_unread` is
/// too, waking a reader that found the buffer empty before the input returned.
pub(crate) fn report_stdin_ready() {
    if let Some(slot) = STDIN_SLOT.get() {
        slot.fire(HEW_IO_READ);
    }
}

/// The live slot for `handle`.
pub(crate) fn lookup(handle: c_int) -> Option<Arc<Slot>> {
    shard(handle).lock().get(&handle).cloned()
}

/// Remove `handle` from the table and close its slot. Waiting operations
/// complete with `ECANCELED`; the returned reference keeps the OS object open
/// until the caller drops it.
pub(crate) fn unregister(handle: c_int) -> Option<Arc<Slot>> {
    let slot = shard(handle).lock().remove(&handle)?;
    crate::observe::record_io_handle_closed();
    slot.close();
    Some(slot)
}

fn slots() -> Vec<Arc<Slot>> {
    TABLE
        .shards
        .iter()
        .flat_map(|shard| shard.0.lock().values().cloned().collect::<Vec<_>>())
        .chain(STDIN_SLOT.get().cloned())
        .collect()
}

// ---------------------------------------------------------------------------
// Poller and reactor thread
// ---------------------------------------------------------------------------

static POLLER: OnceLock<Result<Poller, String>> = OnceLock::new();

/// The process poller. It is created once and never freed, so a slot armed by
/// any runtime generation stays valid.
fn poller() -> io::Result<&'static Poller> {
    POLLER
        .get_or_init(|| Poller::new().map_err(|error| error.to_string()))
        .as_ref()
        .map_err(|error| io::Error::other(error.clone()))
}

static REACTOR_RUNNING: AtomicBool = AtomicBool::new(false);
static REACTOR_STOP: AtomicBool = AtomicBool::new(false);
static REACTOR_HANDLE: InlineMutex<Option<JoinHandle<()>>> = InlineMutex::new(None);

/// When the reactor next wakes on its own, in monotonic nanoseconds: `AWAKE`
/// while it runs, `u64::MAX` when it sleeps with no deadline.
static SLEEP_UNTIL: AtomicU64 = AtomicU64::new(crate::reactor_wait::AWAKE);

/// Windows I/O completions in flight; each owns one retained slot reference.
#[cfg(windows)]
static WINDOWS_IO_IN_FLIGHT: AtomicUsize = AtomicUsize::new(0);

/// Whether shutdown has closed listener admission. An accept attempt refuses
/// to begin once this is set, so no accepted connection can land behind the
/// drain's final idle sample.
static LISTENER_ADMISSION_CLOSED: AtomicBool = AtomicBool::new(false);

pub(crate) fn close_listener_admission() {
    LISTENER_ADMISSION_CLOSED.store(true, Ordering::SeqCst);
    for slot in slots() {
        // A concurrent accept either waits here or observes the closed gate
        // when it attempts to park under the same lock.
        if let Some(listener) = slot.listener() {
            slot.close_admission(listener);
        }
    }
}

pub(crate) fn reset_listener_admission() {
    LISTENER_ADMISSION_CLOSED.store(false, Ordering::SeqCst);
}

pub(crate) fn listener_admission_closed() -> bool {
    LISTENER_ADMISSION_CLOSED.load(Ordering::SeqCst)
}

/// Whether no operation of the program's actors and tasks waits on readiness
/// or is being handed its readiness.
pub(crate) fn drain_is_idle() -> bool {
    WAITERS.load(Ordering::SeqCst) == 0
}

/// Whether any operation, the process root's included, waits on readiness that
/// can still hold the program open. A wait for standard input cannot once a
/// signal asked the program to stop, unless the program waits for shutdown
/// itself (HEW-SPEC-2026 §5.9.3).
pub(crate) fn has_waiters() -> bool {
    waiter_count() != 0 && !(crate::program_end::signal_releases_stdin() && waits_only_for_stdin())
}

pub(crate) fn waiter_count() -> usize {
    WAITERS.load(Ordering::SeqCst) + ROOT_WAITERS.load(Ordering::SeqCst)
}

/// Whether every waiting operation is a read of standard input that has no
/// input to take. A reader leaves the queue before it stops counting, and
/// joins the queue before it counts, so the count is read on both sides.
fn waits_only_for_stdin() -> bool {
    let before = waiter_count();
    let queued = queued_stdin_reads();
    queued != 0 && before == queued && waiter_count() == queued
}

/// Reads of standard input that wait for input: none while a woken reader has
/// yet to look.
pub(crate) fn queued_stdin_reads() -> usize {
    STDIN_SLOT.get().map_or(0, |slot| {
        let state = slot.state.lock();
        if state.readers.front_woken {
            0
        } else {
            state.readers.queue.len()
        }
    })
}

/// The reactor is ticking the process wheel: a timer it collected may still
/// have its callback to run.
static FIRES_TIMERS: AtomicBool = AtomicBool::new(false);

/// Whether a due timer's callback may still run on the reactor.
pub(crate) fn fires_timers() -> bool {
    FIRES_TIMERS.load(Ordering::SeqCst)
}

/// Start the reactor thread if it is not running. Returns false when the
/// poller or the thread cannot be created.
pub(crate) fn ensure_reactor_started() -> bool {
    if REACTOR_RUNNING.load(Ordering::Acquire) {
        return true;
    }
    let mut handle = REACTOR_HANDLE.lock();
    if REACTOR_RUNNING.load(Ordering::Acquire) {
        return true;
    }
    if poller().is_err() {
        crate::set_last_error("hew I/O reactor: no readiness poller");
        return false;
    }
    if let Some(finished) = handle.take() {
        crate::util::report_join_panic("hew I/O reactor thread", finished.join());
    }
    REACTOR_STOP.store(false, Ordering::SeqCst);
    match std::thread::Builder::new()
        .name("hew-io-reactor".into())
        .spawn(reactor_loop)
    {
        Ok(thread) => {
            *handle = Some(thread);
            REACTOR_RUNNING.store(true, Ordering::Release);
            true
        }
        Err(error) => {
            crate::set_last_error(format!("hew I/O reactor: spawn failed: {error}"));
            false
        }
    }
}

/// Wake the reactor when `deadline_ns` falls before its current sleep limit.
/// Called after every insert into the process wheel.
pub(crate) fn timer_inserted(deadline_ns: u64) {
    crate::reactor_wait::inserted(&SLEEP_UNTIL, deadline_ns, || {
        if let Ok(poller) = poller() {
            poller.wake();
        }
    });
}

struct ReactorDriver<'a> {
    poller: &'a Poller,
    events: Vec<Event>,
    wheel: *mut HewTimerWheel,
}

impl crate::reactor_wait::Driver for ReactorDriver<'_> {
    fn stopping(&self) -> bool {
        REACTOR_STOP.load(Ordering::Acquire)
    }

    fn next_deadline(&mut self) -> Option<crate::timer_deadline::Deadline> {
        self.wheel = crate::timer_periodic::process_wheel();
        // SAFETY: the process wheel remains live until the reactor joins.
        unsafe { crate::timer_wheel::timer_wheel_next_deadline(self.wheel) }
    }

    fn now(&self) -> crate::timer_deadline::Deadline {
        crate::timer_wheel::now_for_wheel()
    }

    fn wait(&mut self, timeout: Option<Duration>) -> io::Result<()> {
        let waited = self.poller.wait_for(timeout, &mut self.events);
        #[cfg(test)]
        LOOP_TURNS.fetch_add(1, Ordering::SeqCst);
        waited
    }

    fn dispatch(&mut self) {
        for event in self.events.drain(..) {
            dispatch(event);
        }
    }

    fn tick(&mut self) {
        if !self.wheel.is_null() {
            FIRES_TIMERS.store(true, Ordering::SeqCst);
            // SAFETY: the wheel stays live until the reactor has joined.
            unsafe { crate::timer_wheel::hew_timer_wheel_tick(self.wheel) };
            FIRES_TIMERS.store(false, Ordering::SeqCst);
            crate::program_end::idle_edge_if_parked();
        }
    }
}

fn reactor_loop() {
    let Ok(poller) = poller() else {
        REACTOR_RUNNING.store(false, Ordering::Release);
        return;
    };
    let mut driver = ReactorDriver {
        poller,
        events: Vec::with_capacity(256),
        wheel: std::ptr::null_mut(),
    };
    if let Err(error) = crate::reactor_wait::run(&SLEEP_UNTIL, &mut driver) {
        fail_reactor(&error);
    }
}

#[cfg(unix)]
fn dispatch(event: Event) {
    let Ok(handle) = c_int::try_from(event.token) else {
        return;
    };
    let slot = if handle == STDIN_HANDLE {
        STDIN_SLOT.get().cloned()
    } else {
        lookup(handle)
    };
    if let Some(slot) = slot {
        slot.fire(event.events);
    }
}

#[cfg(windows)]
#[allow(
    clippy::cast_possible_truncation,
    reason = "the token is a slot pointer the poller widened to u64"
)]
fn dispatch(event: Event) {
    // SAFETY: the arm retained exactly this slot reference as its context.
    let slot = unsafe { Arc::from_raw(event.token as usize as *const Slot) };
    WINDOWS_IO_IN_FLIGHT.fetch_sub(1, Ordering::SeqCst);
    let events = if let IoObject::Pipe(pipe) = &slot.object {
        pipe.complete();
        event.events
    } else {
        // SAFETY: the completion has been dequeued; the kernel is done writing.
        (unsafe { (*slot.afd.get()).report() }) | event.events
    };
    slot.fire(events);
}

/// A poll error other than an interrupt leaves no way to learn readiness.
/// Report it once, fail every waiter with it and stop; the next registration
/// starts a fresh reactor.
fn fail_reactor(error: &io::Error) {
    eprintln!("hew: I/O reactor poll failed: {error}");
    crate::set_last_error(format!("hew I/O reactor poll failed: {error}"));
    for slot in slots() {
        for operation in slot.take_waiters() {
            operation.complete(Err(IoFailure::from_io("wait for I/O readiness", error)));
            waiter_removed(&operation);
        }
    }
    REACTOR_RUNNING.store(false, Ordering::Release);
}

/// Cancel and wake every waiting operation. Reactor teardown uses this.
pub(crate) fn cancel_all() -> usize {
    let mut cancelled = 0;
    for slot in slots() {
        for operation in slot.take_waiters() {
            cancelled += usize::from(operation.cancel_and_wake());
            waiter_removed(&operation);
        }
    }
    cancelled
}

/// Stop and join the reactor thread, then cancel what still waits. Runtime
/// cleanup calls this before it frees actors and the process wheel.
pub(crate) fn reactor_shutdown() {
    REACTOR_STOP.store(true, Ordering::SeqCst);
    if let Ok(poller) = poller() {
        poller.wake();
    }
    let handle = REACTOR_HANDLE.lock().take();
    if let Some(handle) = handle {
        crate::util::report_join_panic("hew I/O reactor thread", handle.join());
    }
    REACTOR_RUNNING.store(false, Ordering::Release);
    cancel_all();
    #[cfg(windows)]
    drain_windows_io();
    REACTOR_STOP.store(false, Ordering::SeqCst);
}

/// Cancel every in-flight Windows operation and dequeue each completion, so no slot
/// buffer is released while the kernel may still write it.
#[cfg(windows)]
fn drain_windows_io() {
    let Ok(poller) = poller() else {
        return;
    };
    for slot in slots() {
        let state = slot.state.lock();
        if state.armed != 0 {
            if let IoObject::Pipe(pipe) = &slot.object {
                pipe.cancel();
            } else {
                // SAFETY: a poll is in flight on these buffers.
                unsafe { poller.cancel(slot.afd.get()) };
            }
        }
    }
    let mut events = Vec::new();
    while WINDOWS_IO_IN_FLIGHT.load(Ordering::SeqCst) != 0 {
        if poller
            .wait_for(Some(Duration::from_secs(1)), &mut events)
            .is_err()
        {
            break;
        }
        for event in events.drain(..) {
            dispatch(event);
        }
    }
}

/// Process exit status when the I/O balance check finds open handles or
/// waiting operations after runtime cleanup. Distinct from the actor-leak
/// status (93) and every trap or signal status.
pub const HEW_EXIT_IO_LEAK: i32 = 94;

/// With `HEW_IO_LEAK_CHECK=1`, report handles still open or operations still
/// waiting once runtime cleanup has finished, and exit [`HEW_EXIT_IO_LEAK`].
/// Every resource a program owns is closed by then, so anything left is a
/// leak. Runs after the runtime drops its blocking pool, whose stop joins
/// every job.
pub(crate) fn io_leak_verdict_after_runtime_cleanup() {
    if std::env::var("HEW_IO_LEAK_CHECK").as_deref() != Ok("1") {
        return;
    }
    let handles: usize = TABLE.shards.iter().map(|shard| shard.0.lock().len()).sum();
    let waiting = WAITERS.load(Ordering::SeqCst);
    if handles == 0 && waiting == 0 {
        return;
    }
    eprintln!(
        "hew: I/O leak: {handles} handle(s) open and {waiting} operation(s) waiting after \
         runtime cleanup"
    );
    std::process::exit(HEW_EXIT_IO_LEAK);
}

#[cfg(test)]
pub(crate) fn reactor_running() -> bool {
    REACTOR_RUNNING.load(Ordering::Acquire)
}

#[cfg(test)]
static LOOP_TURNS: AtomicUsize = AtomicUsize::new(0);

#[cfg(test)]
pub(crate) fn loop_turns_for_test() -> usize {
    LOOP_TURNS.load(Ordering::SeqCst)
}

#[cfg(test)]
pub(crate) fn wake_for_test() {
    poller().expect("readiness poller").wake();
}

// FreeBSD's libc and the standard library disagree on the type of a thread id.
#[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
mod tests {
    use super::*;
    use std::os::unix::thread::JoinHandleExt;

    /// Signals that arrive faster than the timeout must not extend the wait:
    /// restarting it in full on each one would never return.
    #[test]
    fn a_stream_of_signals_does_not_extend_a_timed_wait() {
        extern "C" fn ignore(_: c_int) {}
        // SAFETY: an all-zero sigaction is valid, and the handler does nothing.
        let mut previous: libc::sigaction = unsafe { std::mem::zeroed() };
        // SAFETY: as above; SIGURG is ignored by default, so nothing relies on it.
        unsafe {
            let mut action: libc::sigaction = std::mem::zeroed();
            action.sa_sigaction = ignore as *const () as libc::sighandler_t;
            assert_eq!(
                libc::sigaction(libc::SIGURG, &raw const action, &raw mut previous),
                0
            );
        }
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let waiter = std::thread::spawn(move || socket_readable(&listener, 50));
        while !waiter.is_finished() {
            // SAFETY: the thread has not been joined, so its handle is valid.
            unsafe { libc::pthread_kill(waiter.as_pthread_t(), libc::SIGURG) };
            std::thread::sleep(Duration::from_millis(1));
        }
        assert!(!waiter.join().unwrap());
        // SAFETY: restores the action saved above.
        unsafe { libc::sigaction(libc::SIGURG, &raw const previous, std::ptr::null_mut()) };
    }
}
