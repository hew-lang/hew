//! TCP operations on reactor slots.
//!
//! The syscall runs on the waiting task's worker. Submission tries it at once;
//! only a `WouldBlock` stores the operation as the slot's waiter and arms one
//! readiness report. After the report, the task's next status poll tries
//! again, so a spurious report costs one attempt and a re-arm.

use std::cell::RefCell;
use std::ffi::c_int;
use std::io;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

use super::{AcceptedConnection, HewAsyncIo, IoFailure, IoValue};
use crate::program_end::observer::Owner;
use crate::reactor::{Direction, Slot};
use crate::util::MutexExt;
use crate::wake::HewWaker;

/// The readiness half of an operation: its slot, what it does when the
/// socket is ready, and whether the reactor has reported readiness.
pub(super) struct NetOp {
    pub(super) slot: Arc<Slot>,
    direction: Direction,
    /// Held only to advance the operation, and then taken before its state.
    action: Mutex<Action>,
    /// Bytes of a write's item that reached the OS so far, kept outside the
    /// action so that a reader of the result needs no other lock.
    written: AtomicUsize,
    pub(super) ready: AtomicBool,
    /// Started by the process root, not by an actor or task.
    pub(super) started_by_root: bool,
    /// The forked task that reads standard input.
    stdin_task: Option<StdinTask>,
}

/// A forked task's identity among the program's waits, and its execution.
type StdinTask = (Owner, crate::actor_native::wait_graph::TaskRoot);

/// The task `operation` reads standard input for, once only a wake can move it.
pub(crate) fn parked_stdin_task(operation: &HewAsyncIo) -> Option<Owner> {
    let (owner, task) = operation.native.net.as_ref()?.stdin_task.as_ref()?;
    task.upgrade()?.parked().then_some(*owner)
}

impl NetOp {
    pub(super) fn lock_action(&self) -> impl std::ops::Deref<Target = Action> + '_ {
        self.action.lock_or_recover()
    }
}

pub(super) enum Action {
    Read,
    /// Completes once a read would make progress, consuming nothing: a
    /// selection's watch on a socket stream it must not read.
    Readiness,
    Accept,
    /// One line of standard input, taken from the process buffer.
    StdinLine,
    /// A file stream's next read, which the pool runs once the watched
    /// descriptor would not make it wait.
    #[cfg(unix)]
    StreamRead(
        super::file::StreamLoan,
        crate::request_deadline::RequestDeadline,
    ),
    Write {
        data: WriteData,
        finish: Option<hew_cabi::sink::PendingFinish>,
    },
}

impl Action {
    /// A transport read probes for ready bytes, EOF or an error before
    /// consulting the deadline. Only a read that would wait can time out.
    fn probes_readiness(&self, direction: Direction) -> bool {
        match self {
            Self::Read => true,
            Self::Readiness => direction == Direction::Read,
            #[cfg(unix)]
            Self::StreamRead(..) => true,
            _ => false,
        }
    }
}

pub(super) enum WriteData {
    Owned(Arc<super::content::Content>),
    Pending(hew_cabi::sink::PendingBytes),
    /// The caller's bytes, borrowed until the operation is freed. Only the
    /// owning task writes from them, inside its own status poll.
    Borrowed {
        ptr: *const u8,
        len: usize,
    },
}

// SAFETY: the borrowed region is read only by the owning task, which keeps it
// live and unchanged until it frees the operation.
unsafe impl Send for WriteData {}

impl WriteData {
    fn bytes(&self) -> &[u8] {
        match self {
            Self::Owned(bytes) => bytes,
            Self::Pending(bytes) => bytes,
            // SAFETY: see the variant's contract.
            Self::Borrowed { ptr, len } => unsafe { std::slice::from_raw_parts(*ptr, *len) },
        }
    }
}

enum Attempt {
    Done(Result<IoValue, IoFailure>),
    /// A write chunk succeeded and the socket has a timeout: let its timer and
    /// other owners of the action lock in before the next chunk.
    Progressed,
    /// The syscall would block; `progressed` reports a partial write.
    Blocked {
        progressed: bool,
    },
}

/// The most one read takes from the kernel.
const READ_CHUNK: usize = 64 * 1024;

/// The most one nonblocking write offers the kernel. Windows accepts a whole
/// write of any size while its send buffer is not yet full, so an unbounded
/// write to a peer that never reads completes at once and no backpressure is
/// ever observed; bounded writes fill the buffer and meet `WouldBlock` on every
/// platform, with Windows overcommitting at most one chunk.
const WRITE_CHUNK: usize = 1024 * 1024;

thread_local! {
    static READ_BUFFER: RefCell<Box<[u8]>> = RefCell::new(vec![0; READ_CHUNK].into_boxed_slice());
}

fn closed(operation: &str) -> Attempt {
    Attempt::Done(Err(IoFailure::from_io(
        operation,
        &io::Error::from_raw_os_error(libc::EBADF),
    )))
}

/// A failed syscall; only socket errors count toward the TCP counters.
fn failed(tcp: bool, operation: &str, error: &io::Error) -> Attempt {
    if tcp {
        crate::transport::record_tcp_error_kind(error.kind());
    }
    Attempt::Done(Err(IoFailure::from_io(operation, error)))
}

fn attempt_read(slot: &Slot, limit: usize) -> Attempt {
    if slot.take_read_timed_out() {
        return Attempt::Done(Err(super::deadline::timed_out("TCP read")));
    }
    let Some(channel) = slot.bytes() else {
        return closed(&format!("read {}", slot.describe()));
    };
    READ_BUFFER.with_borrow_mut(|buffer| loop {
        match channel.read(&mut buffer[..limit]) {
            Ok(count) => {
                if channel.is_tcp() {
                    crate::transport::count_read(count);
                }
                // An empty read is end of stream.
                return Attempt::Done(Ok(IoValue::Bytes(buffer[..count].to_vec())));
            }
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                return Attempt::Blocked { progressed: false };
            }
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => {
                let operation = format!("read {}", slot.describe());
                return failed(channel.is_tcp(), &operation, &error);
            }
        }
    })
}

fn attempt(
    operation: &HewAsyncIo,
    net: &NetOp,
    action: &Action,
    has_inactivity_timeout: bool,
) -> Attempt {
    let slot = &*net.slot;
    if slot.is_closed() {
        return Attempt::Done(Err(crate::reactor::cancelled_failure(
            "I/O handle closed while waiting",
        )));
    }
    match action {
        Action::Read => attempt_read(
            slot,
            crate::owned_value_budget::read_limit(operation.read_owner().as_ref(), READ_CHUNK),
        ),
        Action::Readiness => {
            // Data, end of stream, an error or a pending connection: the next
            // read or accept will not wait.
            if slot.watch_ready() {
                Attempt::Done(Ok(IoValue::Count(0)))
            } else {
                Attempt::Blocked { progressed: false }
            }
        }
        Action::Accept => {
            if crate::reactor::listener_admission_closed() {
                return Attempt::Done(Err(IoFailure::shutting_down("accept")));
            }
            let Some(listener) = slot.listener() else {
                return closed("accept TCP connection");
            };
            match accept_ready(listener) {
                Ok(Some(handle)) => {
                    Attempt::Done(Ok(IoValue::Connection(AcceptedConnection(handle))))
                }
                Ok(None) => Attempt::Blocked { progressed: false },
                Err(_) if crate::reactor::listener_admission_closed() => {
                    Attempt::Done(Err(IoFailure::shutting_down("accept")))
                }
                Err(error) => failed(true, "accept TCP connection", &error),
            }
        }
        Action::StdinLine => unreachable!("standard input advances under its buffer lock"),
        #[cfg(unix)]
        Action::StreamRead(_, _) => unreachable!("the pool reads a watched file stream"),
        Action::Write { data, .. } => {
            let Some(channel) = slot.bytes() else {
                return closed(&format!("write {}", slot.describe()));
            };
            let bytes = data.bytes();
            let mut progressed = false;
            let mut written = net.written();
            while written < bytes.len() {
                if operation.is_settled() || operation.cap.expired() {
                    return Attempt::Done(Err(io_timed_out()));
                }
                let end = bytes.len().min(written + WRITE_CHUNK);
                match channel.write(&bytes[written..end]) {
                    Ok(0) => {
                        return Attempt::Done(Err(IoFailure::from_io(
                            &format!("write {}", slot.describe()),
                            &io::Error::new(io::ErrorKind::WriteZero, "socket accepted no bytes"),
                        )))
                    }
                    Ok(count) => {
                        if channel.is_tcp() {
                            crate::transport::count_written(count);
                        }
                        written += count;
                        net.written.store(written, Ordering::Release);
                        progressed = true;
                        if has_inactivity_timeout && written < bytes.len() {
                            return Attempt::Progressed;
                        }
                    }
                    Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                        return Attempt::Blocked { progressed };
                    }
                    Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                    Err(error) => {
                        let operation = format!("write {}", slot.describe());
                        return failed(channel.is_tcp(), &operation, &error);
                    }
                }
            }
            Attempt::Done(Ok(IoValue::Count(
                i64::try_from(written).expect("native write count fits i64"),
            )))
        }
    }
}

/// Accept a connection already pending on a non-blocking listener and give
/// it a slot; `None` when none is pending. A listener that has stopped, or
/// stops during the call, is an error.
fn accept_ready(listener: &crate::reactor::Listener) -> io::Result<Option<c_int>> {
    let Some(socket) = listener.socket() else {
        return Err(io::Error::from_raw_os_error(libc::EBADF));
    };
    loop {
        match socket.accept() {
            Ok((stream, _)) => {
                let _ = stream.set_nodelay(true);
                crate::transport::count_accept();
                return Ok(Some(crate::reactor::register(
                    crate::reactor::IoObject::TcpStream(stream),
                )));
            }
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => return Ok(None),
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
}

/// Accept a connection already pending on `slot`'s listener without waiting:
/// a listener stream's `try_recv`. `None` when none is pending or shutdown
/// has closed listener admission.
pub(crate) fn accept_now(slot: &Slot) -> io::Result<Option<c_int>> {
    crate::program_end::note_main_takes_part();
    if crate::reactor::listener_admission_closed() {
        return Ok(None);
    }
    let Some(listener) = slot.listener() else {
        return Err(io::Error::from_raw_os_error(libc::EBADF));
    };
    slot.ensure_nonblocking()?;
    match accept_ready(listener) {
        Err(_) if crate::reactor::listener_admission_closed() => Ok(None),
        accepted => accepted.inspect_err(|error| {
            crate::transport::record_tcp_error_kind(error.kind());
        }),
    }
}

/// Try a single read without registering a waiter or consuming a losing arm.
pub(crate) fn read_now(handle: i32) -> std::task::Poll<Result<Option<Vec<u8>>, IoFailure>> {
    use std::task::Poll;
    let slot = crate::reactor::lookup(handle).ok_or_else(|| IoFailure::invalid("closed stream"))?;
    admit(&slot, &Action::Read, Direction::Read)?;
    let owner = crate::owned_value_budget::current_owner();
    match attempt_read(
        &slot,
        crate::owned_value_budget::read_limit(owner.as_ref(), READ_CHUNK),
    ) {
        Attempt::Progressed => unreachable!("only writes report partial progress"),
        Attempt::Blocked { .. } => Poll::Pending,
        Attempt::Done(Ok(IoValue::Bytes(data))) => {
            Poll::Ready(Ok((!data.is_empty()).then_some(data)))
        }
        Attempt::Done(Err(error)) => Poll::Ready(Err(error)),
        Attempt::Done(Ok(_)) => unreachable!("read produces bytes"),
    }
}

impl NetOp {
    pub(super) fn finish_sink(&self) -> Option<IoFailure> {
        let pending = match &mut *self.action.lock_or_recover() {
            Action::Write { finish, .. } => finish.take(),
            _ => None,
        }?;
        let _ = crate::stream_error::take_last_error();
        pending.finish();
        IoFailure::take_recorded()
    }

    #[cfg(test)]
    pub(super) fn is_ready_for_test(&self) -> bool {
        self.ready.load(Ordering::SeqCst)
    }

    #[cfg(test)]
    pub(super) fn clear_ready_for_test(&self) {
        self.ready.store(false, Ordering::SeqCst);
    }

    pub(super) fn written(&self) -> usize {
        self.written.load(Ordering::Acquire)
    }
}

fn io_timed_out() -> IoFailure {
    super::deadline::timed_out("TCP I/O timeout")
}

/// Whether the wait that a timer would end is over: the socket can make
/// progress.
/// Writes keep to the caller's deadline however ready their socket is.
pub(super) fn wait_is_over(operation: &HewAsyncIo, net: &NetOp, action: &Action) -> bool {
    match action {
        Action::Write { .. } => {
            !operation.cap.expired() && net.slot.stream().is_some_and(crate::reactor::writable)
        }
        action => action.probes_readiness(net.direction) && net.slot.watch_ready(),
    }
}

/// Try the operation's syscall on this worker; on `WouldBlock`, register it
/// as the slot's waiter and arm readiness.
pub(super) fn advance(operation: &Arc<HewAsyncIo>) {
    /// A read that its own reader runs instead of the socket loop.
    enum Delegated {
        Stdin,
        #[cfg(unix)]
        Stream(
            super::file::StreamLoan,
            crate::request_deadline::RequestDeadline,
        ),
    }
    if !operation.is_pending() {
        return;
    }
    let net = operation
        .native
        .net
        .as_ref()
        .expect("advance runs only on readiness operations");
    let (reading, delegated) = {
        let action = net.action.lock_or_recover();
        let delegated = match *action {
            Action::StdinLine => Some(Delegated::Stdin),
            #[cfg(unix)]
            Action::StreamRead(stream, deadline) => Some(Delegated::Stream(stream, deadline)),
            _ => None,
        };
        (action.probes_readiness(net.direction), delegated)
    };
    if !reading && !operation.can_start() {
        return;
    }
    if let Some(delegated) = delegated {
        match delegated {
            Delegated::Stdin => super::stdin::advance(operation, &net.slot),
            #[cfg(unix)]
            Delegated::Stream(stream, deadline) => {
                advance_stream_read(operation, &net.slot, stream, deadline);
            }
        }
        return;
    }
    loop {
        let timeout = net.slot.timeout(net.direction);
        let action = net.action.lock_or_recover();
        if !operation.is_pending() {
            return;
        }
        let attempted = attempt(operation, net, &action, timeout.is_some());
        // Under the lock, so that a timer already waiting for it finds that
        // the wait it was to end has made progress.
        if timeout.is_some()
            && matches!(
                attempted,
                Attempt::Progressed | Attempt::Blocked { progressed: true }
            )
        {
            operation.end_socket_wait();
        }
        match attempted {
            Attempt::Done(result) => {
                operation.complete_with_guard(result, Some(action));
                return;
            }
            Attempt::Progressed => {
                drop(action);
                if !operation.can_start() {
                    return;
                }
            }
            Attempt::Blocked { .. } => {
                drop(action);
                let armed = if reading {
                    operation.has_deadline() || operation.arm_reader_deadline(timeout)
                } else {
                    operation.arm_write_timeout(timeout)
                };
                if !armed {
                    return;
                }
                match net.slot.wait(net.direction, operation) {
                    Ok(true) => {}
                    Ok(false) => return,
                    Err(error) => {
                        operation.complete(Err(error));
                        return;
                    }
                }
                return;
            }
        }
    }
}

/// Read the stream on the pool, or wait on the reactor while that read would
/// wait. A descriptor the reactor cannot watch is read on the pool.
#[cfg(unix)]
fn advance_stream_read(
    operation: &Arc<HewAsyncIo>,
    slot: &Arc<Slot>,
    stream: super::file::StreamLoan,
    deadline: crate::request_deadline::RequestDeadline,
) {
    if !slot.watch_ready() {
        if !operation.has_deadline() && !operation.arm_reader_deadline(None) {
            return;
        }
        match slot.wait(Direction::Read, operation) {
            Ok(_) => return,
            Err(error) if slot.is_closed() => {
                operation.complete(Err(error));
                return;
            }
            Err(_) => {}
        }
    }
    operation
        .native
        .pool_dispatched
        .store(true, std::sync::atomic::Ordering::SeqCst);
    operation.clear_deadline();
    super::file::read_stream(operation, stream, deadline);
}

/// Admit a wait on a handle the program already holds. Shutdown does not
/// refuse it: a termination request refuses new root work (connections,
/// listeners, processes), never a wait on an existing handle.
fn admit(slot: &Slot, action: &Action, direction: Direction) -> Result<(), IoFailure> {
    if crate::runtime::rt_current_opt().is_none() {
        return Err(IoFailure::invalid(
            "asynchronous I/O requires an installed runtime",
        ));
    }
    let kind_matches = match action {
        Action::Accept => slot.listener().is_some(),
        Action::StdinLine => slot.is_stdin(),
        Action::Readiness => !slot.is_stdin(),
        #[cfg(unix)]
        Action::StreamRead(_, _) => !slot.is_stdin(),
        _ => slot.bytes().is_some(),
    };
    if !kind_matches {
        return Err(IoFailure::from_io(
            &format!("wait on {}", slot.describe()),
            &io::Error::from_raw_os_error(libc::EBADF),
        ));
    }
    // Standard input queues concurrent readers; a socket takes one per direction.
    if !slot.is_stdin() && slot.has_waiter(direction) {
        return Err(IoFailure::from_io(
            "I/O handle already has pending I/O",
            &io::Error::from_raw_os_error(libc::EBUSY),
        ));
    }
    slot.ensure_nonblocking().map_err(|error| {
        IoFailure::from_io(&format!("set {} nonblocking", slot.describe()), &error)
    })
}

#[allow(
    clippy::option_option,
    reason = "None is a non-stream operation; Some(None) is an unbounded stream read"
)]
unsafe fn start(
    handle: i32,
    action: Action,
    waker: *const HewWaker,
    stream_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
) -> *const HewAsyncIo {
    let Some(slot) = crate::reactor::lookup(handle) else {
        if let Action::Write {
            finish: Some(pending),
            ..
        } = action
        {
            pending.finish();
        }
        // SAFETY: the caller borrows a valid descriptor through this call.
        let operation = unsafe { HewAsyncIo::with_net(waker, None, stream_owner) };
        operation.complete(Err(IoFailure::from_io(
            "wait on I/O handle",
            &io::Error::from_raw_os_error(libc::EBADF),
        )));
        return Arc::into_raw(operation);
    };
    let direction = match action {
        Action::Write { .. } => Direction::Write,
        Action::Readiness => slot.watch_direction(),
        _ => Direction::Read,
    };
    // SAFETY: the caller's waker contract is forwarded unchanged.
    unsafe { start_on(slot, action, direction, waker, stream_owner) }
}

/// Start a standard-input line read on its slot.
///
/// # Safety
/// `waker` is null or a borrowed valid `HewWaker`; its context is retained.
pub(super) unsafe fn start_stdin_line(
    slot: Arc<Slot>,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller's waker contract is forwarded unchanged.
    unsafe { start_on(slot, Action::StdinLine, Direction::Read, waker, None) }
}

#[allow(
    clippy::option_option,
    reason = "None is a non-stream operation; Some(None) is an unbounded stream read"
)]
unsafe fn start_on(
    slot: Arc<Slot>,
    action: Action,
    direction: Direction,
    waker: *const HewWaker,
    stream_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
) -> *const HewAsyncIo {
    let reading = action.probes_readiness(direction);
    let stdin_task = slot
        .is_stdin()
        .then(crate::actor_native::wait_graph::join::current_task)
        .flatten()
        .map(|task| (Owner::current(), task));
    let net = NetOp {
        slot,
        stdin_task,
        direction,
        ready: AtomicBool::new(false),
        started_by_root: crate::coro_root::current_context_is_process_root(),
        action: Mutex::new(action),
        written: AtomicUsize::new(0),
    };
    // SAFETY: the caller borrows a valid descriptor through this call.
    let operation = unsafe { HewAsyncIo::with_net(waker, Some(net), stream_owner) };
    let net = operation
        .native
        .net
        .as_ref()
        .expect("installed readiness operation");
    // A write's timers limit its wait, so they start when one begins.
    let may_start = match direction {
        _ if reading => true,
        Direction::Write => operation.can_start(),
        Direction::Read => operation.admit(),
    };
    if !may_start {
        return Arc::into_raw(operation);
    }
    let admitted = admit(&net.slot, &net.action.lock_or_recover(), direction);
    match admitted {
        Ok(()) => advance(&operation),
        Err(error) => operation.complete(Err(error)),
    }
    Arc::into_raw(operation)
}

/// Start a one-shot TCP read. EOF is successful empty bytes. The operation
/// holds its connection's slot, so a close while it waits completes it with
/// `ECANCELED` and the socket stays open until the operation is freed.
///
/// # Safety
/// `waker` is null or a borrowed valid `HewWaker`; its context is retained.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tcp_read(
    connection: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller supplies the borrowed readiness descriptor.
    unsafe { start(connection, Action::Read, waker, None) }
}

/// Start a typed stream read whose future content belongs to the retained invocation.
pub(crate) unsafe fn start_tcp_stream_read(
    connection: i32,
    waker: *const HewWaker,
    owner: Option<crate::owned_value_budget::ValueOwner>,
) -> *const HewAsyncIo {
    // SAFETY: the native stream operation retains the transport loan and wake descriptor.
    unsafe { start(connection, Action::Read, waker, Some(owner)) }
}

/// Start a read of the file stream whose descriptor `handle` watches.
///
/// # Safety
/// `stream` remains live and untouched until the operation's cleanup status is
/// ready. `waker` is a borrowed live descriptor.
#[cfg(unix)]
pub(crate) unsafe fn start_watched_stream_read(
    handle: i32,
    stream: *mut crate::stream::HewStream,
    waker: *const HewWaker,
    owner: Option<crate::owned_value_budget::ValueOwner>,
) -> *const HewAsyncIo {
    // SAFETY: the caller keeps the stream loan live through quiescence.
    unsafe {
        start(
            handle,
            Action::StreamRead(
                super::file::StreamLoan::new(stream),
                crate::request_deadline::RequestDeadline::io_cap(),
            ),
            waker,
            Some(owner),
        )
    }
}

/// Watch a stream until its selected I/O direction can make progress. A
/// selection observes a socket stream this way, so a losing arm leaves every
/// byte for the stream's next receive.
///
/// # Safety
/// `waker` is null or a borrowed valid `HewWaker`; its context is retained.
pub(crate) unsafe fn start_readiness_watch(
    connection: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller supplies the borrowed readiness descriptor.
    unsafe { start(connection, Action::Readiness, waker, None) }
}

/// Start a one-shot accept. The operation owns the newly accepted connection
/// until `hew_async_io_take_handle` transfers it to the resume edge. An
/// untaken or late connection is closed when its owning result is discarded.
///
/// # Safety
/// `waker` is null or a borrowed valid `HewWaker`; its context is retained.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tcp_accept(
    listener: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    crate::program_end::note_main_takes_part();
    // SAFETY: the caller supplies the borrowed readiness descriptor.
    unsafe { start(listener, Action::Accept, waker, None) }
}

/// Submit a complete byte write, keeping partial progress across readiness.
/// The bytes stay borrowed until the operation is freed; cancellation can
/// leave a prefix committed to the peer.
///
/// # Safety
/// `data` is null or a valid bytes carrier whose region stays live and
/// unchanged until the operation is freed. `waker` is null or a valid
/// descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tcp_write(
    connection: i32,
    data: *const crate::bytes::BytesTriple,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the carrier and its region.
    let region = unsafe { data.as_ref() }
        .ok_or_else(|| IoFailure::invalid("TCP write carrier is null"))
        .and_then(|data| {
            if data.len > i32::MAX as u32 || (data.len != 0 && data.ptr.is_null()) {
                return Err(IoFailure::invalid(
                    "TCP write region is invalid or its count exceeds i32",
                ));
            }
            if data.len == 0 {
                return Ok(None);
            }
            Ok(Some(WriteData::Borrowed {
                // SAFETY: the source contract supplies a readable active region.
                ptr: unsafe { data.ptr.add(data.offset as usize) },
                len: data.len as usize,
            }))
        });
    match region {
        Ok(Some(data)) => {
            // SAFETY: the region and waker satisfy this function's contract.
            unsafe {
                start(
                    connection,
                    Action::Write { data, finish: None },
                    waker,
                    None,
                )
            }
        }
        Ok(None) => {
            // SAFETY: the borrowed waker obeys the ordinary submission contract.
            let operation = unsafe { HewAsyncIo::new(waker) };
            if operation.admit() {
                operation.complete(Ok(IoValue::Count(0)));
            }
            Arc::into_raw(operation)
        }
        Err(error) => {
            // SAFETY: the borrowed waker obeys the ordinary submission contract.
            let operation = unsafe { HewAsyncIo::new(waker) };
            operation.complete(Err(error));
            Arc::into_raw(operation)
        }
    }
}

/// Submit an owned stream envelope through the same TCP readiness authority.
///
/// # Safety
/// `waker` is null or a valid descriptor.
pub(crate) unsafe fn start_tcp_stream_write(
    connection: i32,
    bytes: Arc<super::content::Content>,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    if bytes.is_empty() {
        // SAFETY: caller lends the descriptor during operation construction.
        let operation = unsafe { HewAsyncIo::new(waker) };
        if operation.admit() {
            operation.complete(Ok(IoValue::Count(0)));
        }
        Arc::into_raw(operation)
    } else {
        let action = Action::Write {
            data: WriteData::Owned(bytes),
            finish: None,
        };
        // SAFETY: the caller supplies the borrowed readiness descriptor.
        unsafe { start(connection, action, waker, None) }
    }
}

pub(super) unsafe fn start_tcp_sink_finish(
    connection: i32,
    bytes: hew_cabi::sink::PendingBytes,
    pending: hew_cabi::sink::PendingFinish,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let action = Action::Write {
        data: WriteData::Pending(bytes),
        finish: Some(pending),
    };
    // SAFETY: the pending backing retains the source loan and the caller lends a live waker.
    unsafe { start(connection, action, waker, None) }
}
