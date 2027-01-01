//! Standard input as a waiting resource.
//!
//! One process buffer holds what has been read from standard input and not
//! yet returned. A line read takes one line from it, filling it first when it
//! holds no complete line. A line handed to an operation that ends without
//! its result being taken goes back to the front of the buffer, so a cancelled
//! read loses nothing it consumed, and `hew_stdin_unread` returns lines a
//! caller took but could not use.
//!
//! On Unix the waiting task's worker reads descriptor 0 only after a
//! zero-timeout `poll` reports it readable, and otherwise waits on the stdin
//! reactor slot. Descriptor 0 stays blocking: `O_NONBLOCK` would change the
//! open file description the terminal and parent shell share. On Windows one
//! reader thread fills the buffer through one complete line and reports
//! readiness on the same slot. WASI runs one thread with nothing else to
//! schedule while it waits, so there the read blocks at submission and the
//! operation is returned complete.

use std::io;
use std::sync::{Arc, Mutex};

use super::{HewAsyncIo, IoFailure, IoValue};
use crate::util::MutexExt;
use crate::wake::HewWaker;

#[derive(Default)]
struct Buffer {
    data: Vec<u8>,
    /// How much of `data` holds no newline, so a long line is scanned once.
    scanned: usize,
    eof: bool,
    error: Option<io::Error>,
}

impl Buffer {
    /// The end of the first line in `data`, its newline included.
    fn line_end(&mut self) -> Option<usize> {
        let end = self.data[self.scanned..]
            .iter()
            .position(|&byte| byte == b'\n')
            .map(|at| self.scanned + at + 1);
        if end.is_none() {
            self.scanned = self.data.len();
        }
        end
    }

    /// Put `bytes` back in front of what has not been read.
    fn unread(&mut self, bytes: impl IntoIterator<Item = u8>) {
        self.data.splice(0..0, bytes);
        self.scanned = 0;
    }
}

static STDIN: Mutex<Buffer> = Mutex::new(Buffer {
    data: Vec::new(),
    scanned: 0,
    eof: false,
    error: None,
});

/// The most one read takes from the OS.
const READ_CHUNK: usize = 64 * 1024;

/// Pause Windows read-ahead at this size once a complete line is available.
#[cfg(windows)]
const BUFFER_LIMIT: usize = 64 * 1024;

#[cfg(windows)]
static ROOM: std::sync::Condvar = std::sync::Condvar::new();

/// One line taken from the buffer, its newline included; empty at end of
/// input. Dropped untaken, it returns to the front of the buffer.
pub(crate) struct Line(Option<Vec<u8>>);

impl Line {
    pub(super) fn bytes(&self) -> &[u8] {
        self.0.as_deref().unwrap_or_default()
    }

    /// The caller has copied the bytes out; nothing returns to the buffer.
    pub(super) fn consume(&mut self) {
        self.0 = None;
    }
}

impl Drop for Line {
    fn drop(&mut self) {
        if let Some(bytes) = self.0.take().filter(|bytes| !bytes.is_empty()) {
            STDIN.lock_or_recover().unread(bytes);
        }
    }
}

fn line(bytes: Vec<u8>) -> IoValue {
    #[cfg(windows)]
    ROOM.notify_all();
    IoValue::StdinLine(Line(Some(bytes)))
}

/// Take the next line, or `None` when the buffer needs input it cannot get
/// without waiting. End of input is reported once per read that meets it, so
/// a terminal can deliver more input after an end-of-file keystroke.
#[cfg(unix)]
fn attempt(buffer: &mut Buffer, operation: &HewAsyncIo) -> Option<Result<IoValue, IoFailure>> {
    attempt_with(buffer, fill, || {
        if operation.cap.expired() {
            Interrupt::TimedOut
        } else if operation.is_pending() {
            Interrupt::None
        } else {
            Interrupt::Ended
        }
    })
}

/// Why a read stops taking input that is ready.
#[cfg(unix)]
#[derive(Clone, Copy)]
enum Interrupt {
    None,
    /// Cancellation or shutdown completed the operation.
    Ended,
    /// The read's deadline passed.
    TimedOut,
}

/// Read until a line ends, input would wait, or the operation is interrupted.
/// Input that stays readable without a newline cannot outlast the deadline,
/// a cancellation or shutdown; what was read stays for the next read.
#[cfg(unix)]
fn attempt_with(
    buffer: &mut Buffer,
    mut fill: impl FnMut(&mut Buffer) -> io::Result<bool>,
    mut interrupt: impl FnMut() -> Interrupt,
) -> Option<Result<IoValue, IoFailure>> {
    loop {
        if let Some(result) = take_buffered(buffer) {
            return Some(result);
        }
        match interrupt() {
            Interrupt::None => {}
            Interrupt::Ended => return None,
            Interrupt::TimedOut => return Some(Err(IoFailure::timed_out())),
        }
        match fill(buffer) {
            Ok(true) => {}
            Ok(false) => return None,
            Err(error) => buffer.error = Some(error),
        }
    }
}

/// Take the next line on wasm32/WASI, polling stdin readiness against `cap`
/// before each blocking read so positive deadlines do not hang waiting for
/// input.
#[cfg(target_arch = "wasm32")]
fn attempt_wasi(
    buffer: &mut Buffer,
    cap: crate::request_deadline::RequestDeadline,
) -> Result<IoValue, IoFailure> {
    loop {
        if let Some(result) = take_buffered(buffer) {
            return result;
        }
        if cap.remaining().is_some() {
            #[cfg(target_os = "wasi")]
            match wait_wasi_stdin(cap) {
                Ok(true) => {}
                Ok(false) => return Err(IoFailure::timed_out()),
                Err(error) => {
                    buffer.error = Some(error);
                    continue;
                }
            }
            #[cfg(not(target_os = "wasi"))]
            if cap.expired() {
                return Err(IoFailure::timed_out());
            }
        }
        if let Err(error) = fill_blocking(buffer) {
            buffer.error = Some(error);
        }
    }
}

#[cfg(target_os = "wasi")]
fn wait_wasi_stdin(cap: crate::request_deadline::RequestDeadline) -> io::Result<bool> {
    loop {
        let Some(remaining_ns) = cap.remaining() else {
            return Ok(true);
        };
        if remaining_ns == 0 {
            return Ok(false);
        }
        let mut poll = libc::pollfd {
            fd: libc::STDIN_FILENO,
            events: libc::POLLIN,
            revents: 0,
        };
        let timeout_ms = i32::try_from(remaining_ns.saturating_add(999_999) / 1_000_000)
            .unwrap_or(i32::MAX)
            .max(1);
        // SAFETY: one valid pollfd with a positive millisecond timeout.
        match unsafe { libc::poll(&raw mut poll, 1, timeout_ms) } {
            0 => return Ok(false),
            ready if ready > 0 => {
                if poll.revents & libc::POLLNVAL != 0 {
                    return Err(io::Error::from_raw_os_error(libc::EBADF));
                }
                if poll.revents & (libc::POLLIN | libc::POLLHUP) != 0 {
                    return Ok(true);
                }
                if poll.revents & libc::POLLERR != 0 {
                    return Err(io::Error::from_raw_os_error(libc::EIO));
                }
            }
            _ => {
                let error = io::Error::last_os_error();
                if error.kind() == io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
        }
    }
}

/// Windows fills the buffer from a reader thread, so a read only takes what
/// is already there.
#[cfg(windows)]
fn attempt(buffer: &mut Buffer, _operation: &HewAsyncIo) -> Option<Result<IoValue, IoFailure>> {
    take_buffered(buffer)
}

/// A line, end of input or error the buffer already holds.
fn take_buffered(buffer: &mut Buffer) -> Option<Result<IoValue, IoFailure>> {
    if let Some(end) = buffer.line_end() {
        let bytes = buffer.data.drain(..end).collect();
        buffer.scanned = 0;
        return Some(Ok(line(bytes)));
    }
    if buffer.eof || buffer.error.is_some() {
        if !buffer.data.is_empty() {
            let bytes = std::mem::take(&mut buffer.data);
            buffer.scanned = 0;
            return Some(Ok(line(bytes)));
        }
        if let Some(error) = buffer.error.take() {
            #[cfg(windows)]
            ROOM.notify_all();
            return Some(Err(IoFailure::from_io("read standard input", &error)));
        }
        buffer.eof = false;
        return Some(Ok(line(Vec::new())));
    }
    None
}

/// Read once from standard input, waiting for it.
#[cfg(target_arch = "wasm32")]
fn fill_blocking(buffer: &mut Buffer) -> io::Result<()> {
    use std::io::Read;
    let mut chunk = vec![0; READ_CHUNK];
    loop {
        match std::io::stdin().read(&mut chunk) {
            Ok(0) => buffer.eof = true,
            Ok(count) => buffer.data.extend_from_slice(&chunk[..count]),
            Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
            Err(error) => return Err(error),
        }
        return Ok(());
    }
}

/// Read once from descriptor 0 if that cannot block. Returns whether the
/// buffer changed.
#[cfg(unix)]
fn fill(buffer: &mut Buffer) -> io::Result<bool> {
    loop {
        let mut poll = libc::pollfd {
            fd: libc::STDIN_FILENO,
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: one valid pollfd, zero timeout.
        match unsafe { libc::poll(&raw mut poll, 1, 0) } {
            0 => return Ok(false),
            ready if ready < 0 => {
                let error = io::Error::last_os_error();
                if error.kind() == io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            _ => {}
        }
        let start = buffer.data.len();
        buffer.data.resize(start + READ_CHUNK, 0);
        // SAFETY: the region past `start` is READ_CHUNK initialized bytes.
        let count = unsafe {
            libc::read(
                libc::STDIN_FILENO,
                buffer.data[start..].as_mut_ptr().cast(),
                READ_CHUNK,
            )
        };
        buffer
            .data
            .truncate(start + usize::try_from(count).unwrap_or(0));
        match count {
            0 => buffer.eof = true,
            count if count < 0 => {
                let error = io::Error::last_os_error();
                // macOS poll(2) reports POLLNVAL for /dev/null, so read decides:
                // a closed descriptor 0 has no input to deliver.
                if error.raw_os_error() == Some(libc::EBADF) {
                    buffer.eof = true;
                    return Ok(true);
                }
                match error.kind() {
                    io::ErrorKind::Interrupted => continue,
                    io::ErrorKind::WouldBlock => return Ok(false),
                    _ => return Err(error),
                }
            }
            _ => {}
        }
        return Ok(true);
    }
}

/// Start the reader thread once. It fills the buffer while there is room and
/// pauses after end of input or an error until a read has reported it.
#[cfg(windows)]
fn ensure_reader() -> Result<(), IoFailure> {
    static STARTED: std::sync::OnceLock<Result<(), io::Error>> = std::sync::OnceLock::new();
    STARTED
        .get_or_init(|| {
            std::thread::Builder::new()
                .name("hew-stdin".into())
                .spawn(reader_loop)
                .map(drop)
        })
        .as_ref()
        .copied()
        .map_err(|error| IoFailure::from_io("start standard input reader", error))
}

#[cfg(windows)]
fn reader_loop() {
    use std::io::Read;
    let mut chunk = vec![0; READ_CHUNK];
    loop {
        {
            let mut buffer = STDIN.lock_or_recover();
            while (buffer.data.len() >= BUFFER_LIMIT && buffer.line_end().is_some())
                || buffer.eof
                || buffer.error.is_some()
            {
                buffer = ROOM
                    .wait(buffer)
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
            }
        }
        let read = std::io::stdin().read(&mut chunk);
        {
            let mut buffer = STDIN.lock_or_recover();
            match read {
                Ok(0) => buffer.eof = true,
                Ok(count) => buffer.data.extend_from_slice(&chunk[..count]),
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                Err(error) => buffer.error = Some(error),
            }
        }
        crate::reactor::report_stdin_ready();
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod native_stdin {
    #[cfg(windows)]
    use super::ensure_reader;
    use super::{attempt, Arc, HewAsyncIo, HewWaker, MutexExt, STDIN};
    use crate::reactor::{Direction, Slot};

    /// Take a line or wait for input. Concurrent reads take lines in the order
    /// they started: a read behind another waits for its turn without
    /// attempting. The buffer lock is held from the turn check until the
    /// operation waits on the slot, so input that arrives in between finds the
    /// waiter.
    pub(crate) fn advance(operation: &Arc<HewAsyncIo>, slot: &Arc<Slot>) {
        #[cfg(windows)]
        if let Err(error) = ensure_reader() {
            operation.complete(Err(error));
            return;
        }
        let mut buffer = STDIN.lock_or_recover();
        if !slot.take_turn(operation) {
            return;
        }
        let result = match attempt(&mut buffer, operation) {
            Some(result) => result,
            None => match slot.wait(Direction::Read, operation) {
                Ok(_) => return,
                Err(error) => Err(error),
            },
        };
        drop(buffer);
        operation.complete(result);
    }

    pub(crate) unsafe fn start_native_read_line(waker: *const HewWaker) -> *const HewAsyncIo {
        // SAFETY: the caller supplies the borrowed readiness descriptor.
        unsafe { super::super::net::start_stdin_line(crate::reactor::stdin_slot(), waker) }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native_stdin::{advance, start_native_read_line};

/// Read one line of standard input at submission; the operation returned is
/// already complete.
#[cfg(target_arch = "wasm32")]
pub(crate) unsafe fn start_blocking_read_line(waker: *const HewWaker) -> *const HewAsyncIo {
    // SAFETY: the caller lends the descriptor through construction.
    let operation = unsafe { HewAsyncIo::new(waker) };
    if !operation.admit() {
        return Arc::into_raw(operation);
    }
    let result = attempt_wasi(&mut STDIN.lock_or_recover(), operation.cap);
    operation.complete(result);
    Arc::into_raw(operation)
}

/// Start reading one line of standard input. The result is the line with its
/// newline, or the final unterminated line; empty bytes mean end of input.
/// Take it with `hew_async_io_take_bytes`; a line that is never taken returns
/// to the input buffer when the operation is freed.
///
/// # Safety
/// `waker` is null or a borrowed valid `HewWaker`; its context is retained.
#[no_mangle]
pub unsafe extern "C" fn hew_async_stdin_read_line(waker: *const HewWaker) -> *const HewAsyncIo {
    crate::generator::refuse("read standard input");
    crate::driver::refuse_host("read standard input");
    // SAFETY: forwarded from caller contract.
    unsafe { crate::platform::host_io::start_stdin_read_line(waker) }
}

/// Put `data` back at the front of standard input, ahead of anything not yet
/// read, so the next read returns it first. `std.io.read_all` hands back the
/// lines it took when a deadline or cancellation stops it partway.
///
/// # Safety
/// `data` is a live managed byte carrier, borrowed for the call.
#[no_mangle]
pub unsafe extern "C" fn hew_stdin_unread(data: *const crate::bytes::BytesTriple) {
    crate::generator::refuse("read standard input");
    crate::driver::refuse_host("read standard input");
    // SAFETY: the caller lends a live carrier.
    let bytes = unsafe { crate::codec::bytes_of(data) };
    if !bytes.is_empty() {
        STDIN.lock_or_recover().unread(bytes.iter().copied());
        #[cfg(not(target_arch = "wasm32"))]
        crate::reactor::report_stdin_ready();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn take_line(buffer: &mut Buffer) -> Line {
        match take_buffered(buffer) {
            Some(Ok(IoValue::StdinLine(line))) => line,
            _ => panic!("a buffered line is ready"),
        }
    }

    /// Input that is always readable and never ends a line holds a read only
    /// until its deadline: the deadline passing after the third read times
    /// the read out, and the bytes stay for the next read.
    #[cfg(unix)]
    #[test]
    fn endless_input_without_a_newline_ends_at_the_deadline() {
        let mut buffer = Buffer::default();
        let mut reads = 0;
        let endless = |buffer: &mut Buffer| {
            buffer.data.resize(buffer.data.len() + READ_CHUNK, b'x');
            Ok(true)
        };
        let deadline = || {
            reads += 1;
            if reads > 3 {
                Interrupt::TimedOut
            } else {
                Interrupt::None
            }
        };
        match attempt_with(&mut buffer, endless, deadline) {
            Some(Err(failure)) => {
                assert_eq!(failure.kind, crate::stream_error::IO_ERROR_KIND_TIMED_OUT);
            }
            _ => panic!("the read times out"),
        }
        assert_eq!(buffer.data.len(), 3 * READ_CHUNK);
        assert_eq!(buffer.scanned, 3 * READ_CHUNK, "each byte is scanned once");
        // Cancellation ends a read the same way, without a result of its own.
        assert!(attempt_with(&mut buffer, endless, || Interrupt::Ended).is_none());
        let newline = |buffer: &mut Buffer| {
            buffer.data.extend_from_slice(b"end\n");
            Ok(true)
        };
        match attempt_with(&mut buffer, newline, || Interrupt::None) {
            Some(Ok(IoValue::StdinLine(mut line))) => {
                assert_eq!(line.bytes().len(), 3 * READ_CHUNK + 4);
                assert!(line.bytes().ends_with(b"xend\n"));
                line.consume();
            }
            _ => panic!("the line completes"),
        }
        assert!(buffer.data.is_empty());
    }

    #[test]
    fn an_untaken_line_returns_to_the_front_and_a_taken_one_does_not() {
        let mut buffer = STDIN.lock_or_recover();
        let saved = std::mem::take(&mut *buffer);
        buffer.data = b"first\r\nsecond\npartial".to_vec();
        let first = take_line(&mut buffer);
        assert_eq!(first.bytes(), b"first\r\n");
        drop(buffer);
        // Freed without a take, as when a deadline cancels the read.
        drop(first);
        let mut buffer = STDIN.lock_or_recover();
        let mut again = take_line(&mut buffer);
        assert_eq!(again.bytes(), b"first\r\n");
        again.consume();
        drop(buffer);
        drop(again);
        let mut buffer = STDIN.lock_or_recover();
        let mut second = take_line(&mut buffer);
        assert_eq!(second.bytes(), b"second\n");
        second.consume();
        // The unterminated tail waits for more input until end of input.
        buffer.eof = true;
        let mut tail = take_line(&mut buffer);
        assert_eq!(tail.bytes(), b"partial");
        tail.consume();
        let end = take_line(&mut buffer);
        assert!(end.bytes().is_empty());
        assert!(!buffer.eof, "end of input is reported once per read");
        *buffer = saved;
        drop(buffer);
        drop(second);
        drop(tail);
        drop(end);
    }
}
