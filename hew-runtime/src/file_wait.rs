//! Whole reads of files that may have nothing to read yet: pipes, terminals and
//! other devices. A shutdown request that finds one waiting ends it.

use std::fs::File;
use std::io::{self, Read};
use std::path::Path;

#[cfg(unix)]
use crate::async_io::library::{LibraryWait, SocketCancellation};

/// Open `path` to read it. A pipe without a writer is waited for by the read.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
pub(crate) fn open(path: &Path) -> io::Result<File> {
    use std::os::fd::AsRawFd;
    use std::os::unix::fs::OpenOptionsExt;

    let file = std::fs::OpenOptions::new()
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
    File::open(path)
}

/// The content of the file at `path`.
pub(crate) fn read(path: &Path) -> io::Result<Vec<u8>> {
    read_to_end(&mut open(path)?)
}

/// The rest of `file`.
pub(crate) fn read_to_end(file: &mut File) -> io::Result<Vec<u8>> {
    #[cfg(unix)]
    if !file.metadata()?.file_type().is_file() {
        return wait_to_end(file, None);
    }
    let mut data = Vec::new();
    file.read_to_end(&mut data)?;
    Ok(data)
}

/// The rest of `file`, for a caller that can give up.
#[cfg(unix)]
pub(crate) fn read_to_end_for(file: &mut File, caller: &SocketCancellation) -> io::Result<Vec<u8>> {
    if file.metadata()?.file_type().is_file() {
        return read_to_end(file);
    }
    wait_to_end(file, Some(caller))
}

#[cfg(unix)]
fn wait_to_end(file: &mut File, caller: Option<&SocketCancellation>) -> io::Result<Vec<u8>> {
    use std::io::Write;
    use std::os::fd::AsRawFd;
    use std::os::unix::net::UnixStream;

    let (woken, wake) = UnixStream::pair()?;
    wake.set_nonblocking(true)?;
    let wake = std::sync::Arc::new(move || {
        // A full buffer has woken the read already.
        let _ = (&wake).write(&[0]);
    });
    let wait = {
        let wake = std::sync::Arc::clone(&wake);
        LibraryWait::begin(move || wake())
    };
    if let Some(caller) = caller {
        caller.on_interrupt(move || wake());
    }
    let watch = |fd| libc::pollfd {
        fd,
        events: libc::POLLIN,
        revents: 0,
    };
    let mut watched = [watch(file.as_raw_fd()), watch(woken.as_raw_fd())];
    let mut chunk = vec![0; 64 * 1024];
    let mut data = Vec::new();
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
            match file.read(&mut chunk) {
                Ok(0) => return Ok(data),
                Ok(count) => data.extend_from_slice(&chunk[..count]),
                Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
                Err(error) => return Err(error),
            }
        } else if wait.ended() || caller.is_some_and(SocketCancellation::is_cancelled) {
            return Err(io::Error::from_raw_os_error(
                crate::stream_error::CANCELLED_ERRNO,
            ));
        }
    }
}

#[cfg(all(test, any(target_os = "linux", target_os = "freebsd")))]
mod tests {
    use super::*;
    use crate::program_end::{request, Origin};
    use std::io::Write;
    use std::sync::mpsc;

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

        /// Read it on a thread of its own, which reports having begun to.
        fn read(&self) -> std::thread::JoinHandle<io::Result<Vec<u8>>> {
            let (opened, open) = mpsc::channel();
            let path = self.path.clone();
            let reader = std::thread::spawn(move || {
                let mut file = super::open(&path)?;
                opened.send(()).unwrap();
                read_to_end(&mut file)
            });
            open.recv().unwrap();
            reader
        }
    }

    #[test]
    fn a_read_waits_for_a_pipes_writers() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        let reader = fifo.read();
        let mut writer = std::fs::OpenOptions::new()
            .write(true)
            .open(&fifo.path)
            .unwrap();
        writer.write_all(b"one ").unwrap();
        writer.write_all(b"two").unwrap();
        drop(writer);
        assert_eq!(reader.join().unwrap().unwrap(), b"one two");
    }

    #[test]
    fn a_request_ends_a_read_that_waits() {
        let _runtime = crate::runtime_test_guard();
        let fifo = Fifo::new();
        let parked = fifo.read();
        while !crate::async_io::library::has_parked_waits() {
            std::thread::yield_now();
        }
        request(Origin::Program, None);
        let error = parked.join().unwrap().unwrap_err();
        assert_eq!(
            error.raw_os_error(),
            Some(crate::stream_error::CANCELLED_ERRNO)
        );
        let later = fifo.read();
        std::fs::write(&fifo.path, b"late").unwrap();
        assert_eq!(later.join().unwrap().unwrap(), b"late");
    }
}
