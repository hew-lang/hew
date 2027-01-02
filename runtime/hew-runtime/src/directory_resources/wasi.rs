//! WASI preview1 descriptor-relative directory operations.
//!
//! The host's path_open performs beneath-descriptor resolution, including safe
//! relative symlinks and parent components. The nocwd libc entry forwards this
//! exact descriptor instead of searching ambient/preopened path names. Native
//! POSIX openat does not provide this contract; this adapter is WASI-only.

use std::ffi::CString;
use std::fs::File;
use std::io;
use std::os::fd::{AsRawFd, FromRawFd};
use std::path::Path;

#[derive(Debug)]
pub(crate) struct Dir(File);

fn path_string(path: &Path) -> io::Result<CString> {
    CString::new(path.as_os_str().as_encoded_bytes())
        .map_err(|_| io::Error::new(io::ErrorKind::InvalidInput, "path contains interior NUL"))
}

fn owned_file(descriptor: libc::c_int) -> io::Result<File> {
    if descriptor < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: a successful WASI open transfers one uniquely owned descriptor.
    Ok(unsafe { File::from_raw_fd(descriptor) })
}

fn open_read_only(path: &Path, flags: libc::c_int) -> io::Result<File> {
    let path = path_string(path)?;
    // SAFETY: the path lives through the call. Both callers use read-only
    // flags without O_CREAT, so open needs no mode argument. WASI libc
    // resolves the path through host-supplied preopens.
    owned_file(unsafe { libc::open(path.as_ptr(), libc::O_RDONLY | flags) })
}

pub(crate) fn open_nofollow(path: &Path) -> io::Result<File> {
    open_read_only(path, libc::O_NOFOLLOW | libc::O_NONBLOCK)
}

impl Dir {
    pub(super) fn open_root(path: impl AsRef<Path>) -> io::Result<Self> {
        open_read_only(path.as_ref(), libc::O_DIRECTORY).map(Self)
    }

    fn open_with(&self, path: &Path, flags: libc::c_int) -> io::Result<File> {
        let path = path_string(path)?;
        // SAFETY: the directory retains its descriptor and path lives through
        // the call. This WASI-specific entry forwards to path_open on that
        // descriptor, with host-enforced confinement and symlink resolution.
        owned_file(unsafe {
            libc::__wasilibc_nocwd_openat_nomode(self.0.as_raw_fd(), path.as_ptr(), flags)
        })
    }

    pub(crate) fn open(&self, path: impl AsRef<Path>) -> io::Result<File> {
        self.open_with(path.as_ref(), libc::O_RDONLY)
    }

    pub(crate) fn create(&self, path: impl AsRef<Path>) -> io::Result<File> {
        self.open_with(
            path.as_ref(),
            libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC,
        )
    }

    pub(super) fn open_dir(&self, path: impl AsRef<Path>) -> io::Result<Self> {
        self.open_with(path.as_ref(), libc::O_RDONLY | libc::O_DIRECTORY)
            .map(Self)
    }
}
