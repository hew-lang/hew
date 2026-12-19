use crate::async_io::library::SocketCancellation;
use crate::util::MutexExt;
use std::fs::File;
use std::io::{self, Read, Write};

/// Open `path` to read it. A pipe without a writer is waited for by the read.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
pub(crate) fn open(path: &std::path::Path) -> io::Result<File> {
    use std::os::unix::fs::OpenOptionsExt;

    let file = std::fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NONBLOCK)
        .open(path)?;
    set_blocking(&file)?;
    Ok(file)
}

/// Restore ordinary blocking I/O after a nonblocking FIFO acquisition.
pub(crate) fn set_blocking(file: &File) -> io::Result<()> {
    use std::os::fd::AsRawFd as _;
    // SAFETY: `file` owns the descriptor, and these calls take no pointers.
    unsafe {
        let flags = libc::fcntl(file.as_raw_fd(), libc::F_GETFL);
        if flags == -1
            || libc::fcntl(file.as_raw_fd(), libc::F_SETFL, flags & !libc::O_NONBLOCK) == -1
        {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}

/// Read the remaining bytes until EOF or caller cancellation.
pub(crate) fn read_to_end_for(file: &mut File, caller: &SocketCancellation) -> io::Result<Vec<u8>> {
    if may_wait(file)? {
        return Wait::begin(caller)?.read_to_end(file);
    }
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    Ok(content)
}

/// Write all bytes unless the caller cancels.
pub(crate) fn write_all_for(
    file: &mut File,
    content: &[u8],
    caller: &SocketCancellation,
) -> io::Result<()> {
    if may_wait(file)? {
        return Wait::begin(caller)?.write_all(file, content);
    }
    file.write_all(content)
}

/// Wait until a read of `file` would not, or its caller gives up.
#[cfg(target_vendor = "apple")]
pub(crate) fn wait_to_read(file: &File, caller: &SocketCancellation) -> io::Result<()> {
    if may_wait(file)? {
        return Wait::begin(caller)?.ready(file, Direction::Read);
    }
    Ok(())
}

fn may_wait(file: &File) -> io::Result<bool> {
    Ok(!file.metadata()?.file_type().is_file())
}

fn cancelled() -> io::Error {
    io::Error::from_raw_os_error(crate::stream_error::CANCELLED_ERRNO)
}

#[derive(Clone, Copy)]
enum Direction {
    Read,
    Write,
}

struct Wait<'a> {
    woken: std::io::PipeReader,
    caller: &'a SocketCancellation,
}

impl<'a> Wait<'a> {
    fn begin(caller: &'a SocketCancellation) -> io::Result<Self> {
        let (woken, wake) = std::io::pipe()?;
        // Closing the writer makes the cancellation descriptor readable. It
        // never blocks even when two cancellation paths race.
        let wake = std::sync::Mutex::new(Some(wake));
        caller.on_interrupt(move || {
            wake.lock_or_recover().take();
        });
        Ok(Self { woken, caller })
    }

    /// Wait until `file` is ready.
    fn ready(&self, file: &File, direction: Direction) -> io::Result<()> {
        loop {
            match poll(file, direction, &self.woken) {
                Ok(_) if self.caller.is_explicitly_cancelled() => return Err(cancelled()),
                Ok(_) if self.caller.is_timed_out() => {
                    return Err(io::Error::from_raw_os_error(
                        crate::transport::etimedout_errno(),
                    ));
                }
                Ok(true) => return Ok(()),
                Ok(false) => {}
                Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                Err(error) => return Err(error),
            }
        }
    }

    fn read_to_end(&self, file: &mut File) -> io::Result<Vec<u8>> {
        let mut chunk = vec![0; 64 * 1024];
        let mut data = Vec::new();
        loop {
            self.ready(file, Direction::Read)?;
            match file.read(&mut chunk) {
                Ok(0) => return Ok(data),
                Ok(count) => data.extend_from_slice(&chunk[..count]),
                Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                Err(error) => return Err(error),
            }
        }
    }

    fn write_all(&self, file: &mut File, mut content: &[u8]) -> io::Result<()> {
        while !content.is_empty() {
            self.ready(file, Direction::Write)?;
            // A pipe that is ready takes this much without a wait.
            match file.write(&content[..content.len().min(libc::PIPE_BUF)]) {
                Ok(0) => return Err(io::ErrorKind::WriteZero.into()),
                Ok(count) => content = &content[count..],
                Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                Err(error) => return Err(error),
            }
        }
        Ok(())
    }
}

/// Wait until `file` is ready or `woken` has something to read, and answer
/// whether `file` is.
#[cfg(all(unix, not(target_vendor = "apple")))]
fn poll(file: &File, direction: Direction, woken: &std::io::PipeReader) -> io::Result<bool> {
    use std::os::fd::AsRawFd;

    let events = match direction {
        Direction::Read => libc::POLLIN,
        Direction::Write => libc::POLLOUT,
    };
    let watch = |fd, events| libc::pollfd {
        fd,
        events,
        revents: 0,
    };
    let mut watched = [
        watch(file.as_raw_fd(), events),
        watch(woken.as_raw_fd(), libc::POLLIN),
    ];
    // SAFETY: both descriptors are open, and `watched` is writable for both.
    if unsafe { libc::poll(watched.as_mut_ptr(), 2, -1) } == -1 {
        return Err(io::Error::last_os_error());
    }
    Ok(watched[0].revents != 0)
}

/// Wait until `file` is ready or `woken` has something to read, and answer
/// whether `file` is. Of the calls that wait here, only this one reports the
/// end of a FIFO.
#[cfg(target_vendor = "apple")]
fn poll(file: &File, direction: Direction, woken: &std::io::PipeReader) -> io::Result<bool> {
    use std::os::fd::AsRawFd;

    unsafe extern "C" {
        // The variant that takes sets of any size.
        #[link_name = "select$DARWIN_EXTSN"]
        fn select(
            count: libc::c_int,
            read: *mut u32,
            write: *mut u32,
            error: *mut u32,
            timeout: *mut libc::timeval,
        ) -> libc::c_int;
    }
    let (file, woken) = (file.as_raw_fd(), woken.as_raw_fd());
    let place = |fd: i32| {
        (
            fd.unsigned_abs() as usize / 32,
            1 << (fd.unsigned_abs() % 32),
        )
    };
    let last = file.max(woken);
    let mut sets = [(); 2].map(|()| vec![0_u32; place(last).0 + 1]);
    let waits = match direction {
        Direction::Read => 0,
        Direction::Write => 1,
    };
    for (set, fd) in [(waits, file), (0, woken)] {
        let (word, bit) = place(fd);
        sets[set][word] |= bit;
    }
    let [read, write] = &mut sets;
    // SAFETY: both descriptors are open, and both sets hold `last + 1` bits.
    let ready = unsafe {
        select(
            last + 1,
            read.as_mut_ptr(),
            write.as_mut_ptr(),
            std::ptr::null_mut(),
            std::ptr::null_mut(),
        )
    };
    if ready == -1 {
        return Err(io::Error::last_os_error());
    }
    let (word, bit) = place(file);
    Ok(sets[waits][word] & bit != 0)
}
