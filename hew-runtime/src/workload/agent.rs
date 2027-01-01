//! Local Workload API transport. The agent supplies trust anchors, so the
//! connector must never dial an IP address or a remote filesystem authority.

use super::{invalid, io, Path};
use hyper_util::rt::TokioIo;
use std::path::PathBuf;
use tonic::transport::{Channel, Endpoint};

pub(super) fn socket_path(uri: &str) -> io::Result<PathBuf> {
    let path = uri
        .strip_prefix("unix:")
        .filter(|s| s.starts_with('/') && !s.contains(['?', '#']))
        .ok_or_else(|| invalid("expected a unix: SPIFFE endpoint"))?;
    if path.starts_with("//") && (!path.starts_with("///") || path.starts_with("////")) {
        return Err(invalid("SPIFFE endpoint must not contain an authority"));
    }
    let path = crate::transport::unix_socket_path(uri)
        .ok_or_else(|| invalid("SPIFFE requires an absolute local socket path"))?;
    #[cfg(unix)]
    let path = path.to_owned();
    #[cfg(windows)]
    let path = PathBuf::from(path.to_string_lossy().replace('/', "\\"));
    Ok(path)
}

pub(super) async fn connect(path: &Path) -> Result<Channel, tonic::transport::Error> {
    let path = path.to_path_buf();
    // Tonic needs an HTTP/2 authority. Only our connector opens sockets.
    Endpoint::from_static("http://localhost")
        .connect_with_connector(tower::service_fn(move |_| {
            let path = path.clone();
            async move { open(&path).await.map(TokioIo::new) }
        }))
        .await
}

#[cfg(unix)]
async fn open(path: &Path) -> io::Result<tokio::net::UnixStream> {
    crate::generator::host("use the network", || tokio::net::UnixStream::connect(path)).await
}

#[cfg(windows)]
async fn open(path: &Path) -> io::Result<impl tokio::io::AsyncRead + tokio::io::AsyncWrite> {
    use socket2::{Domain, SockAddr, Socket, Type};
    let address = SockAddr::unix(path)?;
    let socket = tokio::task::spawn_blocking(move || {
        let socket = crate::generator::host("use the network", || {
            Socket::new(Domain::UNIX, Type::STREAM, None)
        })?;
        socket.connect_timeout(&address, std::time::Duration::from_secs(2))?;
        Ok::<_, io::Error>(socket)
    })
    .await??;
    register(socket)
}

/// Tokio exposes Winsock stream readiness through its TCP wrapper. Use only
/// byte I/O on the connected `AF_UNIX` handle. This conversion never dials.
#[cfg(windows)]
pub(super) fn register(socket: socket2::Socket) -> io::Result<tokio::net::TcpStream> {
    socket.set_nonblocking(true)?;
    tokio::net::TcpStream::from_std(socket.into())
}
