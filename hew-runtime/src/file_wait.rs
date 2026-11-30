//! Opens, whole reads and whole writes of files that may make their caller
//! wait: pipes, terminals and other devices. A shutdown request that finds one
//! waiting ends it.

use std::fs::{File, OpenOptions};
use std::io::{self, Read, Write};
use std::path::Path;

#[cfg(unix)]
use crate::async_io::library::{LibraryWait, SocketCancellation};
#[cfg(unix)]
use crate::util::MutexExt;

/// Open `path` to read it. A pipe without a writer is waited for by the read.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
pub(crate) fn open(path: &Path) -> io::Result<File> {
    use std::os::fd::AsRawFd;
    use std::os::unix::fs::OpenOptionsExt;

    let file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NONBLOCK)
        .open(path)?;
    // SAFETY: `file` owns the descriptor, and these calls take no pointers.
    unsafe {
        let flags = libc::fcntl(file.as_raw_fd(), libc::F_GETFL);
        if flags == -1
            || libc::fcntl(file.as_raw_fd(), libc::F_SETFL, flags & !libc::O_NONBLOCK) == -1
        {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(file)
}

/// Open `path` to read it. Here a pipe without a writer has reached its end for
/// a wait, so the open waits for one.
#[cfg(not(any(target_os = "linux", target_os = "freebsd")))]
pub(crate) fn open(path: &Path) -> io::Result<File> {
    open_with(path, OpenOptions::new().read(true))
}

/// Open `path`. The open of one end of a pipe waits for its other end.
pub(crate) fn open_with(path: &Path, options: &OpenOptions) -> io::Result<File> {
    #[cfg(unix)]
    if is_pipe(path) {
        return Wait::begin(None)?.open(path, options);
    }
    options.open(path)
}

/// The content of the file at `path`.
pub(crate) fn read(path: &Path) -> io::Result<Vec<u8>> {
    #[cfg(all(unix, not(any(target_os = "linux", target_os = "freebsd"))))]
    if is_pipe(path) {
        let wait = Wait::begin(None)?;
        let mut file = wait.open(path, OpenOptions::new().read(true))?;
        return wait.read_to_end(&mut file);
    }
    read_to_end(&mut open(path)?)
}

/// The rest of `file`.
pub(crate) fn read_to_end(file: &mut File) -> io::Result<Vec<u8>> {
    #[cfg(unix)]
    if may_wait(file)? {
        return Wait::begin(None)?.read_to_end(file);
    }
    let mut data = Vec::new();
    file.read_to_end(&mut data)?;
    Ok(data)
}

/// Write `content` to the file at `path`, opened with `options`.
pub(crate) fn write(path: &Path, options: &OpenOptions, content: &[u8]) -> io::Result<()> {
    #[cfg(unix)]
    if is_pipe(path) {
        let wait = Wait::begin(None)?;
        let mut file = wait.open(path, options)?;
        return wait.write_all(&mut file, content);
    }
    write_all(&mut options.open(path)?, content)
}

/// Write all of `content` to `file`.
pub(crate) fn write_all(file: &mut File, content: &[u8]) -> io::Result<()> {
    #[cfg(unix)]
    if may_wait(file)? {
        return Wait::begin(None)?.write_all(file, content);
    }
    file.write_all(content)
}

/// [`read_to_end`], for a caller that can give up.
#[cfg(unix)]
pub(crate) fn read_to_end_for(file: &mut File, caller: &SocketCancellation) -> io::Result<Vec<u8>> {
    if may_wait(file)? {
        return Wait::begin(Some(caller))?.read_to_end(file);
    }
    read_to_end(file)
}

/// [`write_all`], for a caller that can give up.
#[cfg(unix)]
pub(crate) fn write_all_for(
    file: &mut File,
    content: &[u8],
    caller: &SocketCancellation,
) -> io::Result<()> {
    if may_wait(file)? {
        return Wait::begin(Some(caller))?.write_all(file, content);
    }
    file.write_all(content)
}

/// Wait until a read of `file` would not, or its caller gives up.
#[cfg(target_vendor = "apple")]
pub(crate) fn wait_to_read(file: &File, caller: &SocketCancellation) -> io::Result<()> {
    if may_wait(file)? {
        return Wait::begin(Some(caller))?.ready(file, Direction::Read);
    }
    Ok(())
}

#[cfg(unix)]
fn is_pipe(path: &Path) -> bool {
    use std::os::unix::fs::FileTypeExt;

    std::fs::metadata(path).is_ok_and(|metadata| metadata.file_type().is_fifo())
}

#[cfg(unix)]
fn may_wait(file: &File) -> io::Result<bool> {
    Ok(!file.metadata()?.file_type().is_file())
}

#[cfg(unix)]
fn cancelled() -> io::Error {
    io::Error::from_raw_os_error(crate::stream_error::CANCELLED_ERRNO)
}

#[cfg(unix)]
#[derive(Clone, Copy)]
enum Direction {
    Read,
    Write,
}

/// The pipe an operation is opening one end of, and what ends that wait.
#[cfg(unix)]
#[derive(Default)]
struct Opening {
    path: Option<std::path::PathBuf>,
    both_ends: Option<File>,
}

#[cfg(unix)]
impl Opening {
    /// Opening both ends does not wait, and while they stay open neither does
    /// the open of one.
    fn end(&mut self) {
        use std::os::unix::fs::OpenOptionsExt;

        if let Some(path) = &self.path {
            self.both_ends = OpenOptions::new()
                .read(true)
                .write(true)
                .custom_flags(libc::O_NONBLOCK)
                .open(path)
                .ok();
        }
    }
}

/// The waits of one operation, until a shutdown request that found it waiting,
/// or its caller, ends them.
#[cfg(unix)]
struct Wait<'a> {
    woken: std::os::unix::net::UnixStream,
    opening: std::sync::Arc<std::sync::Mutex<Opening>>,
    request: LibraryWait,
    caller: Option<&'a SocketCancellation>,
}

#[cfg(unix)]
impl<'a> Wait<'a> {
    fn begin(caller: Option<&'a SocketCancellation>) -> io::Result<Self> {
        use std::sync::Arc;

        let (woken, wake) = std::os::unix::net::UnixStream::pair()?;
        wake.set_nonblocking(true)?;
        let opening = Arc::<std::sync::Mutex<Opening>>::default();
        let wake = {
            let opening = Arc::clone(&opening);
            Arc::new(move || {
                opening.lock_or_recover().end();
                // A full buffer has woken the wait already.
                let _ = (&wake).write(&[0]);
            })
        };
        let request = {
            let wake = Arc::clone(&wake);
            LibraryWait::begin(move || wake())
        };
        if let Some(caller) = caller {
            caller.on_interrupt(move || wake());
        }
        Ok(Self {
            woken,
            opening,
            request,
            caller,
        })
    }

    fn is_over(&self) -> bool {
        self.request.ended() || self.caller.is_some_and(SocketCancellation::is_cancelled)
    }

    /// Open one end of the pipe at `path`.
    fn open(&self, path: &Path, options: &OpenOptions) -> io::Result<File> {
        self.opening.lock_or_recover().path = Some(path.to_owned());
        let file = if self.is_over() {
            Err(cancelled())
        } else {
            options.open(path)
        };
        *self.opening.lock_or_recover() = Opening::default();
        if self.is_over() {
            return Err(cancelled());
        }
        file
    }

    /// Wait until `file` is ready.
    fn ready(&self, file: &File, direction: Direction) -> io::Result<()> {
        loop {
            match poll(file, direction, &self.woken) {
                Ok(true) => return Ok(()),
                Ok(false) if self.is_over() => return Err(cancelled()),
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
fn poll(
    file: &File,
    direction: Direction,
    woken: &std::os::unix::net::UnixStream,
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
fn poll(
    file: &File,
    direction: Direction,
    woken: &std::os::unix::net::UnixStream,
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

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use crate::program_end::{request, Origin};

    struct Fifo {
        path: std::path::PathBuf,
        _directory: tempfile::TempDir,
    }

    impl Fifo {
        fn new() -> Self {
            let directory = tempfile::tempdir().unwrap();
            let path = directory.path().join("fifo");
            let name = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
            // SAFETY: the name is a live C string.
            assert_eq!(unsafe { libc::mkfifo(name.as_ptr(), 0o600) }, 0);
            Self {
                path,
                _directory: directory,
            }
        }

        /// Run `work` on it, on a thread of its own.
        fn run<T: Send + 'static>(
            &self,
            work: impl FnOnce(&Path) -> io::Result<T> + Send + 'static,
        ) -> std::thread::JoinHandle<io::Result<T>> {
            let path = self.path.clone();
            std::thread::spawn(move || work(&path))
        }

        /// Run `work` on it until a shutdown request ends its wait.
        fn end<T: Send + std::fmt::Debug + 'static>(
            &self,
            work: impl FnOnce(&Path) -> io::Result<T> + Send + 'static,
            waits: impl Fn() -> bool,
        ) {
            let parked = self.run(work);
            while !(crate::async_io::library::has_parked_waits() && waits()) {
                std::thread::yield_now();
            }
            request(Origin::Program, None);
            let error = parked.join().unwrap().unwrap_err();
            assert_eq!(
                error.raw_os_error(),
                Some(crate::stream_error::CANCELLED_ERRNO)
            );
        }
    }

    /// More than a pipe holds.
    fn large() -> Vec<u8> {
        (0..=u8::MAX).cycle().take(1 << 20).collect()
    }

    /// Whether a write to the pipe would wait.
    fn is_full(pipe: &File) -> bool {
        use std::os::fd::AsRawFd;

        let mut watched = libc::pollfd {
            fd: pipe.as_raw_fd(),
            events: libc::POLLOUT,
            revents: 0,
        };
        // SAFETY: the descriptor is open, and `watched` is writable.
        unsafe { libc::poll(&raw mut watched, 1, 0) == 0 }
    }

    fn write(path: &Path, content: &[u8]) -> io::Result<()> {
        super::write(path, OpenOptions::new().write(true), content)
    }

    #[test]
    fn a_read_waits_for_a_pipes_writers() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        let reader = fifo.run(read);
        let mut writer = OpenOptions::new().write(true).open(&fifo.path).unwrap();
        writer.write_all(b"one ").unwrap();
        writer.write_all(b"two").unwrap();
        drop(writer);
        assert_eq!(reader.join().unwrap().unwrap(), b"one two");
    }

    #[test]
    fn a_write_waits_for_a_pipes_reader() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        let writer = fifo.run(|path| write(path, &large()));
        assert_eq!(std::fs::read(&fifo.path).unwrap(), large());
        writer.join().unwrap().unwrap();
    }

    #[test]
    fn a_request_ends_a_read_that_waits() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        fifo.end(read, || true);
        let later = fifo.run(read);
        std::fs::write(&fifo.path, b"late").unwrap();
        assert_eq!(later.join().unwrap().unwrap(), b"late");
    }

    #[test]
    fn a_request_ends_an_open_that_waits() {
        for options in [
            OpenOptions::new().read(true),
            OpenOptions::new().write(true),
        ] {
            let _runtime = crate::runtime_test_guard();
            let options = options.clone();
            Fifo::new().end(move |path| open_with(path, &options), || true);
        }
    }

    #[test]
    fn a_request_ends_a_write_that_waits() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        let reader = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&fifo.path)
            .unwrap();
        fifo.end(|path| write(path, &large()), || is_full(&reader));
        drop(reader);
        let later = fifo.run(|path| write(path, b"late"));
        assert_eq!(std::fs::read(&fifo.path).unwrap(), b"late");
        later.join().unwrap().unwrap();
    }
}
