//! Ports for tests that have to know a port before anything listens on it.

use std::fs::{self, File, TryLockError};
use std::io;
use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr};
use std::sync::{Mutex, PoisonError};

use socket2::{Domain, Socket, Type};

/// Every supported system hands out ephemeral ports from 10000 or higher, so
/// a bind to port zero elsewhere on the machine never lands in this range.
const PORTS: std::ops::Range<u16> = 7000..10000;

static HELD: Mutex<Vec<File>> = Mutex::new(Vec::new());

/// A loopback TCP and UDP port that stays this process's to bind, release and
/// bind again until the process ends.
///
/// A port learned by binding port zero and closing the socket can go to any
/// other process before the test uses it. Bind port zero and keep the socket
/// when the test can; use this when a program under test binds the port, or
/// when the port has to be free and then taken again.
///
/// # Panics
///
/// Panics when the lock directory cannot be used or no port is left.
#[must_use]
pub fn reserve_loopback_port() -> u16 {
    let directory = std::env::temp_dir().join("hew-test-ports");
    fs::create_dir_all(&directory).expect("create the test port directory");
    let mut held = HELD.lock().unwrap_or_else(PoisonError::into_inner);
    for port in PORTS {
        let lock = File::create(directory.join(port.to_string())).expect("open a test port lock");
        match lock.try_lock() {
            Ok(()) => {}
            Err(TryLockError::WouldBlock) => continue,
            Err(TryLockError::Error(error)) => panic!("lock test port {port}: {error}"),
        }
        // Something outside the tests may already serve on this port.
        if unused(port) {
            held.push(lock);
            return port;
        }
    }
    panic!("no test port is free in {PORTS:?}");
}

/// Whether nothing that a test program could meet holds the port, for TCP or
/// UDP.
///
/// One address is not enough: macOS lets a bind to 127.0.0.1 succeed while
/// another process listens on `*`, a listener on `::1` never conflicts with an
/// IPv4 bind, and Windows reports a dual-stack listener only to a dual-stack
/// bind.
fn unused(port: u16) -> bool {
    // The flag is `IPV6_V6ONLY`, which IPv4 sockets do not have.
    let probes: [(IpAddr, bool); 5] = [
        (Ipv4Addr::UNSPECIFIED.into(), false),
        (Ipv4Addr::LOCALHOST.into(), false),
        (Ipv6Addr::UNSPECIFIED.into(), true),
        (Ipv6Addr::UNSPECIFIED.into(), false),
        (Ipv6Addr::LOCALHOST.into(), true),
    ];
    probes.into_iter().all(|(address, only_v6)| {
        [Type::STREAM, Type::DGRAM].into_iter().all(|kind| {
            match bind(SocketAddr::new(address, port), only_v6, kind) {
                Ok(_) => true,
                // A host without IPv6 has nothing listening there.
                Err(error) => address.is_ipv6() && no_such_address(&error),
            }
        })
    })
}

fn no_such_address(error: &io::Error) -> bool {
    #[cfg(unix)]
    let no_family = libc::EAFNOSUPPORT;
    #[cfg(windows)]
    let no_family = 10047; // WSAEAFNOSUPPORT
    error.kind() == io::ErrorKind::AddrNotAvailable || error.raw_os_error() == Some(no_family)
}

/// Binds a socket without the `SO_REUSEADDR` that the standard listener sets:
/// BSD systems let such a bind share a port with a listener on a narrower or
/// wider address.
fn bind(address: SocketAddr, only_v6: bool, kind: Type) -> io::Result<Socket> {
    let socket = Socket::new(Domain::for_address(address), kind, None)?;
    if address.is_ipv6() {
        socket.set_only_v6(only_v6)?;
    }
    socket.bind(&address.into())?;
    Ok(socket)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::net::{TcpListener, UdpSocket};

    #[test]
    fn a_reserved_port_is_not_handed_out_twice() {
        let first = reserve_loopback_port();
        let second = reserve_loopback_port();
        assert_ne!(first, second);
        for port in [first, second] {
            drop(TcpListener::bind((Ipv4Addr::LOCALHOST, port)).expect("bind the reserved port"));
            TcpListener::bind((Ipv4Addr::LOCALHOST, port)).expect("bind it again");
        }
    }

    #[test]
    fn a_port_something_else_holds_is_never_handed_out() {
        for address in ["0.0.0.0:0", "127.0.0.1:0", "[::]:0", "[::1]:0"] {
            // A host without IPv6 cannot hold a port there.
            if let Ok(listener) = TcpListener::bind(address) {
                let port = listener.local_addr().expect("listener address").port();
                assert!(!unused(port), "TCP listener on {address}");
            } else {
                assert!(address.starts_with('['), "bind {address}");
            }
            if let Ok(socket) = UdpSocket::bind(address) {
                let port = socket.local_addr().expect("socket address").port();
                assert!(!unused(port), "UDP socket on {address}");
            }
        }
        // Windows makes the standard `[::]` sockets above IPv6-only.
        let any = SocketAddr::new(Ipv6Addr::UNSPECIFIED.into(), 0);
        for kind in [Type::STREAM, Type::DGRAM] {
            if let Ok(socket) = bind(any, false, kind) {
                if kind == Type::STREAM {
                    socket.listen(1).expect("listen");
                }
                let address = socket.local_addr().expect("dual-stack address");
                let port = address.as_socket().expect("an IP address").port();
                assert!(!unused(port), "dual-stack {kind:?} socket on [::]");
            }
        }
    }
}
