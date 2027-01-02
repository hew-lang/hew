//! Pathname Unix sockets shared by node transports and workload agents.

use std::path::{Component, Path};

use socket2::{Domain, SockAddr, Socket, Type};

/// Accept absolute, local socket paths. On Windows a file URI uses an extra
/// slash before the drive, while Winsock expects a native drive path.
pub(crate) fn unix_socket_path(address: &str) -> Option<&Path> {
    let name = if let Some(uri) = address.strip_prefix("unix://") {
        // Refuse an authority even on systems that treat //host as a path.
        let drive_or_path = uri.strip_prefix('/')?;
        if cfg!(windows) {
            drive_or_path
        } else {
            uri
        }
    } else {
        address.strip_prefix("unix:").unwrap_or(address)
    };
    let path = Path::new(name);
    if name.contains('\0')
        || !path.is_absolute()
        || path.file_name().is_none()
        || path.components().any(|part| part == Component::ParentDir)
    {
        return None;
    }
    #[cfg(windows)]
    if !matches!(
        path.components().next(),
        Some(Component::Prefix(prefix)) if matches!(prefix.kind(), std::path::Prefix::Disk(_))
    ) || name[2..].contains(':')
    {
        return None;
    }
    SockAddr::unix(path).ok()?;
    Some(path)
}

/// Keep the pathname guard alive until the socket has closed. Never unlink
/// on bind failure: an existing file may belong to a different process.
pub(super) fn bind(path: &Path) -> std::io::Result<(Socket, SocketPath)> {
    let socket = crate::generator::host("use the network", || {
        Socket::new(Domain::UNIX, Type::STREAM, None)
    })?;
    socket.bind(&SockAddr::unix(path)?)?;
    let guard = SocketPath::new(path)?;
    socket.listen(128)?;
    Ok((socket, guard))
}

#[cfg(unix)]
pub(super) struct SocketPath {
    path: std::path::PathBuf,
    device: u64,
    inode: u64,
}

#[cfg(unix)]
impl SocketPath {
    fn new(path: &Path) -> std::io::Result<Self> {
        use std::os::unix::fs::{FileTypeExt, MetadataExt};
        let metadata = path.symlink_metadata()?;
        if !metadata.file_type().is_socket() {
            return Err(std::io::Error::other("socket path was replaced"));
        }
        Ok(Self {
            path: path.to_owned(),
            device: metadata.dev(),
            inode: metadata.ino(),
        })
    }
}

#[cfg(unix)]
impl Drop for SocketPath {
    fn drop(&mut self) {
        use std::os::unix::fs::{FileTypeExt, MetadataExt};
        // A replacement listener may already be using the same pathname.
        if self.path.symlink_metadata().is_ok_and(|metadata| {
            metadata.file_type().is_socket()
                && metadata.dev() == self.device
                && metadata.ino() == self.inode
        }) {
            let _ = std::fs::remove_file(&self.path);
        }
    }
}

/// Winsock creates a reparse point. Keep a handle to that object so cleanup
/// can never follow a replacement path or remove another process's file.
#[cfg(windows)]
pub(super) struct SocketPath(std::fs::File);

#[cfg(windows)]
impl SocketPath {
    fn new(path: &Path) -> std::io::Result<Self> {
        use std::os::windows::{fs::OpenOptionsExt, io::AsRawHandle};
        use windows_sys::Win32::{
            Storage::FileSystem::{
                FileAttributeTagInfo, GetFileInformationByHandleEx, DELETE,
                FILE_ATTRIBUTE_TAG_INFO, FILE_FLAG_OPEN_REPARSE_POINT, FILE_READ_ATTRIBUTES,
            },
            System::SystemServices::IO_REPARSE_TAG_AF_UNIX,
        };

        let file = std::fs::OpenOptions::new()
            .access_mode(DELETE | FILE_READ_ATTRIBUTES)
            .custom_flags(FILE_FLAG_OPEN_REPARSE_POINT)
            .open(path)?;
        let mut info = FILE_ATTRIBUTE_TAG_INFO::default();
        // SAFETY: the file owns a live handle and the output buffer matches
        // the requested information class and size.
        let result = unsafe {
            GetFileInformationByHandleEx(
                file.as_raw_handle(),
                FileAttributeTagInfo,
                (&raw mut info).cast(),
                u32::try_from(std::mem::size_of_val(&info)).unwrap(),
            )
        };
        if result == 0 {
            return Err(std::io::Error::last_os_error());
        }
        if info.ReparseTag != IO_REPARSE_TAG_AF_UNIX {
            return Err(std::io::Error::other("socket path was replaced"));
        }
        Ok(Self(file))
    }
}

#[cfg(windows)]
impl Drop for SocketPath {
    fn drop(&mut self) {
        use std::os::windows::io::AsRawHandle;
        use windows_sys::Win32::Storage::FileSystem::{
            FileDispositionInfo, SetFileInformationByHandle, FILE_DISPOSITION_INFO,
        };

        let disposition = FILE_DISPOSITION_INFO { DeleteFile: true };
        // SAFETY: the validated socket file is open with DELETE access and
        // the input buffer matches the requested information class and size.
        unsafe {
            SetFileInformationByHandle(
                self.0.as_raw_handle(),
                FileDispositionInfo,
                (&raw const disposition).cast(),
                u32::try_from(std::mem::size_of_val(&disposition)).unwrap(),
            );
        }
    }
}
