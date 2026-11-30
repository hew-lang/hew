//! Opens, whole reads and whole writes of files that may make their caller
//! wait: pipes, terminals and other devices. A shutdown request that finds one
//! waiting ends it.

use std::fs::{File, OpenOptions};
use std::io::{self, Read, Write};
use std::path::Path;

#[cfg(unix)]
use crate::async_io::library::{LibraryWait, SocketCancellation};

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
/// a poll, so the open waits for one.
#[cfg(not(any(target_os = "linux", target_os = "freebsd")))]
pub(crate) fn open(path: &Path) -> io::Result<File> {
    open_with(path, OpenOptions::new().read(true))
}

/// Open `path`. The open of one end of a pipe waits for its other end.
pub(crate) fn open_with(path: &Path, options: &OpenOptions) -> io::Result<File> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::FileTypeExt;

        if std::fs::metadata(path).is_ok_and(|metadata| metadata.file_type().is_fifo()) {
            return open_pipe(path, options);
        }
    }
    options.open(path)
}

#[cfg(unix)]
fn open_pipe(path: &Path, options: &OpenOptions) -> io::Result<File> {
    use crate::util::MutexExt;
    use std::os::unix::fs::OpenOptionsExt;

    let both_ends = std::sync::Mutex::new(None);
    let pipe = path.to_owned();
    // Opening both ends does not wait, and while they stay open neither does
    // the open of one.
    let wait = LibraryWait::begin(move || {
        *both_ends.lock_or_recover() = OpenOptions::new()
            .read(true)
            .write(true)
            .custom_flags(libc::O_NONBLOCK)
            .open(&pipe)
            .ok();
    });
    let file = options.open(path)?;
    if wait.ended() {
        return Err(cancelled());
    }
    Ok(file)
}

/// The content of the file at `path`.
pub(crate) fn read(path: &Path) -> io::Result<Vec<u8>> {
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

/// Make `content` all of the file at `path`.
pub(crate) fn write(path: &Path, content: &[u8]) -> io::Result<()> {
    let mut options = OpenOptions::new();
    options.write(true).create(true).truncate(true);
    write_all(&mut open_with(path, &options)?, content)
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

#[cfg(unix)]
fn may_wait(file: &File) -> io::Result<bool> {
    Ok(!file.metadata()?.file_type().is_file())
}

#[cfg(unix)]
fn cancelled() -> io::Error {
    io::Error::from_raw_os_error(crate::stream_error::CANCELLED_ERRNO)
}

/// The waits of one whole read or write, until a shutdown request that found
/// it waiting, or its caller, ends them.
#[cfg(unix)]
struct Wait<'a> {
    woken: std::os::unix::net::UnixStream,
    request: LibraryWait,
    caller: Option<&'a SocketCancellation>,
}

#[cfg(unix)]
impl<'a> Wait<'a> {
    fn begin(caller: Option<&'a SocketCancellation>) -> io::Result<Self> {
        let (woken, wake) = std::os::unix::net::UnixStream::pair()?;
        wake.set_nonblocking(true)?;
        let wake = std::sync::Arc::new(move || {
            // A full buffer has woken the wait already.
            let _ = (&wake).write(&[0]);
        });
        let request = {
            let wake = std::sync::Arc::clone(&wake);
            LibraryWait::begin(move || wake())
        };
        if let Some(caller) = caller {
            caller.on_interrupt(move || wake());
        }
        Ok(Self {
            woken,
            request,
            caller,
        })
    }

    /// Wait until `file` has `events` to report.
    fn ready(&self, file: &File, events: libc::c_short) -> io::Result<()> {
        use std::os::fd::AsRawFd;

        let watch = |fd, events| libc::pollfd {
            fd,
            events,
            revents: 0,
        };
        let mut watched = [
            watch(file.as_raw_fd(), events),
            watch(self.woken.as_raw_fd(), libc::POLLIN),
        ];
        loop {
            // SAFETY: both descriptors are open, and `watched` is writable for both.
            if unsafe { libc::poll(watched.as_mut_ptr(), 2, -1) } == -1 {
                let error = io::Error::last_os_error();
                if error.kind() == io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            if watched[0].revents != 0 {
                return Ok(());
            }
            if self.request.ended() || self.caller.is_some_and(SocketCancellation::is_cancelled) {
                return Err(cancelled());
            }
        }
    }

    fn read_to_end(&self, file: &mut File) -> io::Result<Vec<u8>> {
        let mut chunk = vec![0; 64 * 1024];
        let mut data = Vec::new();
        loop {
            self.ready(file, libc::POLLIN)?;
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
            self.ready(file, libc::POLLOUT)?;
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
        ) {
            let parked = self.run(work);
            while !crate::async_io::library::has_parked_waits() {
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
        fifo.end(read);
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
            Fifo::new().end(move |path| open_with(path, &options));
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
        fifo.end(|path| write(path, &large()));
        drop(reader);
        let later = fifo.run(|path| write(path, b"late"));
        assert_eq!(std::fs::read(&fifo.path).unwrap(), b"late");
        later.join().unwrap().unwrap();
    }
}
