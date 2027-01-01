//! Cancellable TCP reads and writes beneath TLS and WebSocket framing.

use hew_runtime::async_io::library::SocketCancellation;
use std::io::{self, Read, Write};
use std::net::TcpStream;
use std::sync::Arc;
use std::time::{Duration, Instant};

#[cfg(windows)]
use std::os::windows::io::AsRawSocket;
#[cfg(windows)]
use windows_sys::Win32::Networking::WinSock::{
    WSAGetLastError, WSAPoll, POLLRDNORM, POLLWRNORM, SOCKET_ERROR, WSAPOLLFD, WSAPOLL_EVENT_FLAGS,
};

const CANCEL_INTERVAL: Duration = Duration::from_millis(25);

#[derive(Debug)]
pub(super) struct CancellableTcp {
    socket: TcpStream,
    /// During a server upgrade tungstenite yields on `WouldBlock` so the
    /// listener can check admission and its handshake deadline.
    #[cfg(windows)]
    passthrough: bool,
    read_timeout: Option<Duration>,
    write_timeout: Option<Duration>,
    cancellation: Option<Arc<SocketCancellation>>,
}

impl CancellableTcp {
    pub(super) fn new(socket: TcpStream) -> io::Result<Self> {
        // A Winsock blocking timeout can leave the stream indeterminate.
        // Non-blocking I/O reports exact progress before a cancellable wait.
        #[cfg(windows)]
        socket.set_nonblocking(true)?;
        Ok(Self {
            read_timeout: socket.read_timeout()?,
            write_timeout: socket.write_timeout()?,
            socket,
            cancellation: None,
            #[cfg(windows)]
            passthrough: false,
        })
    }

    pub(super) fn set_cancellation(&mut self, cancellation: Option<Arc<SocketCancellation>>) {
        self.cancellation = cancellation;
    }

    pub(super) fn read_timeout_config(&self) -> Option<Duration> {
        self.read_timeout
    }

    pub(super) fn write_timeout_config(&self) -> Option<Duration> {
        self.write_timeout
    }

    pub(super) fn read_with_deadline(
        &mut self,
        buffer: &mut [u8],
        deadline: Option<Instant>,
    ) -> io::Result<usize> {
        #[cfg(windows)]
        {
            self.socket_io_deadline(deadline, POLLRDNORM, |socket| socket.read(buffer))
        }
        #[cfg(not(windows))]
        self.socket_io_deadline(
            deadline,
            self.read_timeout,
            TcpStream::set_read_timeout,
            |socket| socket.read(buffer),
        )
    }

    pub(super) fn write_with_deadline(
        &mut self,
        buffer: &[u8],
        deadline: Option<Instant>,
    ) -> io::Result<usize> {
        #[cfg(windows)]
        {
            // A nonblocking Winsock send can accept a large frame in one
            // call even with a small SO_SNDBUF. Keep a cancellation point
            // between chunks. The framer retains the unsent suffix.
            const WRITE_CHUNK: usize = 64 * 1024;
            let bytes = if self.cancellation.is_some() {
                &buffer[..buffer.len().min(WRITE_CHUNK)]
            } else {
                buffer
            };
            self.socket_io_deadline(deadline, POLLWRNORM, |socket| socket.write(bytes))
        }
        #[cfg(not(windows))]
        self.socket_io_deadline(
            deadline,
            self.write_timeout,
            TcpStream::set_write_timeout,
            |socket| socket.write(buffer),
        )
    }

    // A plain WebSocket or split TLS stream has separate reader and writer
    // handles for the same socket. Restore only the option this operation used.
    #[cfg(not(windows))]
    fn socket_io_deadline(
        &mut self,
        deadline: Option<Instant>,
        configured_timeout: Option<Duration>,
        set_timeout: fn(&TcpStream, Option<Duration>) -> io::Result<()>,
        mut operation: impl FnMut(&mut TcpStream) -> io::Result<usize>,
    ) -> io::Result<usize> {
        if self.cancellation.is_none() {
            let Some(deadline) = deadline else {
                return operation(&mut self.socket);
            };
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Err(io::ErrorKind::TimedOut.into());
            }
            set_timeout(&self.socket, Some(left))?;
            let result = operation(&mut self.socket);
            let _ = set_timeout(&self.socket, configured_timeout);
            return result;
        }
        let result = loop {
            let interval = self
                .wait(deadline)
                .and_then(|left| set_timeout(&self.socket, Some(left)));
            if let Err(error) = interval {
                break Err(error);
            }
            match operation(&mut self.socket) {
                Err(error)
                    if matches!(
                        error.kind(),
                        io::ErrorKind::WouldBlock | io::ErrorKind::TimedOut
                    ) => {}
                result => break result,
            }
        };
        // Never replace a successful partial transfer with an error. That
        // would make the caller retry bytes already sent or received.
        let _ = set_timeout(&self.socket, configured_timeout);
        result
    }

    pub(super) fn set_read_timeout(&mut self, timeout: Option<Duration>) -> io::Result<()> {
        self.socket.set_read_timeout(timeout)?;
        self.read_timeout = timeout;
        Ok(())
    }

    pub(super) fn set_write_timeout(&mut self, timeout: Option<Duration>) -> io::Result<()> {
        self.socket.set_write_timeout(timeout)?;
        self.write_timeout = timeout;
        Ok(())
    }

    /// Choose whether the caller handles `WouldBlock`. On Windows the
    /// underlying socket stays nonblocking even when we wait for readiness.
    pub(super) fn set_nonblocking(&mut self, enabled: bool) -> io::Result<()> {
        self.socket.set_nonblocking(enabled || cfg!(windows))?;
        #[cfg(windows)]
        {
            self.passthrough = enabled;
        }
        Ok(())
    }

    fn wait(&self, deadline: Option<Instant>) -> io::Result<Duration> {
        if self
            .cancellation
            .as_ref()
            .is_some_and(|cancellation| cancellation.is_cancelled())
        {
            // WouldBlock preserves rustls's partially received and buffered
            // records. Interrupted would be retried by complete_io itself.
            return Err(io::ErrorKind::WouldBlock.into());
        }
        let remaining = deadline
            .map(|deadline| deadline.saturating_duration_since(Instant::now()))
            .into_iter()
            .chain(
                self.cancellation
                    .as_ref()
                    .and_then(|cancel| cancel.remaining()),
            )
            .min()
            .unwrap_or(CANCEL_INTERVAL);
        if remaining.is_zero() {
            return Err(io::ErrorKind::TimedOut.into());
        }
        Ok(remaining.min(CANCEL_INTERVAL))
    }

    #[cfg(windows)]
    fn socket_io_deadline(
        &mut self,
        deadline: Option<Instant>,
        interest: WSAPOLL_EVENT_FLAGS,
        mut operation: impl FnMut(&mut TcpStream) -> io::Result<usize>,
    ) -> io::Result<usize> {
        if self.passthrough {
            return operation(&mut self.socket);
        }
        loop {
            let _ = self.wait(deadline)?;
            match operation(&mut self.socket) {
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {}
                result => return result,
            }
            let timeout = if self.cancellation.is_none() && deadline.is_none() {
                -1
            } else {
                // Clamp sub-millisecond positive remainders to 1 ms so WSAPoll
                // does not busy-spin with a zero timeout until expiry.
                i32::try_from(self.wait(deadline)?.as_millis())
                    .expect("cancellation interval fits i32 milliseconds")
                    .max(1)
            };
            let mut poll = WSAPOLLFD {
                fd: usize::try_from(self.socket.as_raw_socket())
                    .expect("Windows socket fits its ABI"),
                events: interest,
                revents: 0,
            };
            // SAFETY: one live socket in a writable poll descriptor.
            if unsafe { WSAPoll(&raw mut poll, 1, timeout) } == SOCKET_ERROR {
                // SAFETY: reads this thread's Winsock error from the failed poll.
                return Err(io::Error::from_raw_os_error(unsafe { WSAGetLastError() }));
            }
        }
    }
}

impl std::ops::Deref for CancellableTcp {
    type Target = TcpStream;

    fn deref(&self) -> &Self::Target {
        &self.socket
    }
}

impl Read for CancellableTcp {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        let deadline = self.read_timeout.map(|timeout| Instant::now() + timeout);
        self.read_with_deadline(buffer, deadline)
    }
}

impl Write for CancellableTcp {
    fn write(&mut self, buffer: &[u8]) -> io::Result<usize> {
        let deadline = self.write_timeout.map(|timeout| Instant::now() + timeout);
        self.write_with_deadline(buffer, deadline)
    }

    fn flush(&mut self) -> io::Result<()> {
        if self.cancellation.is_some() {
            let _ = self.wait(None)?;
        }
        self.socket.flush()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::net::TcpListener;

    #[test]
    fn a_cancellable_write_preserves_the_other_framers_read_timeout() {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let socket = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (mut peer, _) = listener.accept().unwrap();
        let reader = socket.try_clone().unwrap();
        let mut writer = CancellableTcp::new(socket).unwrap();
        reader
            .set_read_timeout(Some(Duration::from_secs(2)))
            .unwrap();
        let before = reader.read_timeout().unwrap();
        writer.set_cancellation(Some(Arc::new(SocketCancellation::default())));
        writer.write_all(b"x").unwrap();
        writer.set_cancellation(None);
        assert_eq!(reader.read_timeout().unwrap(), before);
        let mut byte = [0];
        peer.read_exact(&mut byte).unwrap();
        assert_eq!(byte, *b"x");
    }
}
