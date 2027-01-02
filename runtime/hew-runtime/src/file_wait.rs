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
    // A read that would not wait proceeds even past the caller's deadline.
    if may_wait(file)? && !read_ready_now(file) {
        return Wait::begin(caller)?.ready(file, Direction::Read);
    }
    Ok(())
}

/// Whether a read of `file` would return now: queued bytes, the end of a
/// pipe or an error. A probe that fails leaves the answer to the read.
#[cfg(unix)]
pub(crate) fn read_ready_now(file: &File) -> bool {
    if !may_wait(file).unwrap_or(true) {
        return true;
    }
    loop {
        match poll(file, Direction::Read, None) {
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            ready => return ready.unwrap_or(true),
        }
    }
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
            match poll(file, direction, Some(&self.woken)) {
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
/// whether `file` is. Without `woken`, answer at once.
#[cfg(all(unix, not(target_vendor = "apple")))]
fn poll(
    file: &File,
    direction: Direction,
    woken: Option<&std::io::PipeReader>,
) -> io::Result<bool> {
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
        watch(woken.map_or(-1, AsRawFd::as_raw_fd), libc::POLLIN),
    ];
    let timeout = if woken.is_some() { -1 } else { 0 };
    // SAFETY: both entries are open descriptors or ignored (-1), and
    // `watched` is writable for both.
    if unsafe { libc::poll(watched.as_mut_ptr(), 2, timeout) } == -1 {
        return Err(io::Error::last_os_error());
    }
    Ok(watched[0].revents != 0)
}

/// Wait until `file` is ready or `woken` has something to read, and answer
/// whether `file` is. Without `woken`, answer at once. Of the calls that
/// wait here, only this one reports the end of a FIFO.
#[cfg(target_vendor = "apple")]
fn poll(
    file: &File,
    direction: Direction,
    woken: Option<&std::io::PipeReader>,
) -> io::Result<bool> {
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
    let (file, woken) = (file.as_raw_fd(), woken.map(AsRawFd::as_raw_fd));
    let place = |fd: i32| {
        (
            fd.unsigned_abs() as usize / 32,
            1 << (fd.unsigned_abs() % 32),
        )
    };
    let last = woken.map_or(file, |woken| file.max(woken));
    let mut sets = [(); 2].map(|()| vec![0_u32; place(last).0 + 1]);
    let waits = match direction {
        Direction::Read => 0,
        Direction::Write => 1,
    };
    for (set, fd) in std::iter::once((waits, file)).chain(woken.map(|woken| (0, woken))) {
        let (word, bit) = place(fd);
        sets[set][word] |= bit;
    }
    let [read, write] = &mut sets;
    let mut now = libc::timeval {
        tv_sec: 0,
        tv_usec: 0,
    };
    let timeout = if woken.is_some() {
        std::ptr::null_mut()
    } else {
        &raw mut now
    };
    // SAFETY: the descriptors are open, both sets hold `last + 1` bits, and
    // `timeout` is null or points to `now`.
    let ready = unsafe {
        select(
            last + 1,
            read.as_mut_ptr(),
            write.as_mut_ptr(),
            std::ptr::null_mut(),
            timeout,
        )
    };
    if ready == -1 {
        return Err(io::Error::last_os_error());
    }
    let (word, bit) = place(file);
    Ok(sets[waits][word] & bit != 0)
}
