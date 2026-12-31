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
    reserve_from(PORTS).unwrap_or_else(|| panic!("no test port is free in {PORTS:?}"))
}

fn reserve_from(ports: impl IntoIterator<Item = u16>) -> Option<u16> {
    let directory = std::env::temp_dir().join("hew-test-ports");
    fs::create_dir_all(&directory).expect("create the test port directory");
    let mut held = HELD.lock().unwrap_or_else(PoisonError::into_inner);
    for port in ports {
        let lock = File::create(directory.join(port.to_string())).expect("open a test port lock");
        match lock.try_lock() {
            Ok(()) => {}
            Err(TryLockError::WouldBlock) => continue,
            Err(TryLockError::Error(error)) => panic!("lock test port {port}: {error}"),
        }
        // Something outside the tests may already serve on this port.
        if unused(port) {
            held.push(lock);
            return Some(port);
        }
    }
    None
}

/// Whether no socket on this machine holds the port, for TCP or UDP.
///
/// One address is not enough: macOS lets a bind to 127.0.0.1 succeed while
/// another process listens on `*`, and a listener on `::1` never conflicts
/// with an IPv4 bind.
fn unused(port: u16) -> bool {
    let addresses: [IpAddr; 4] = [
        Ipv4Addr::UNSPECIFIED.into(),
        Ipv4Addr::LOCALHOST.into(),
        Ipv6Addr::UNSPECIFIED.into(),
        Ipv6Addr::LOCALHOST.into(),
    ];
    addresses.into_iter().all(|address| {
        [Type::STREAM, Type::DGRAM].into_iter().all(|kind| {
            // A host without IPv6 cannot bind those addresses on any port.
            bind(address, port, kind).is_ok() || bind(address, 0, kind).is_err()
        })
    })
}

/// Binds and closes one socket, without the `SO_REUSEADDR` that the standard
/// listener sets: BSD systems let such a bind share a port with a listener on
/// a narrower or wider address.
fn bind(address: IpAddr, port: u16, kind: Type) -> io::Result<()> {
    let address = SocketAddr::new(address, port);
    let socket = Socket::new(Domain::for_address(address), kind, None)?;
    if address.is_ipv6() {
        socket.set_only_v6(true)?;
    }
    socket.bind(&address.into())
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
                assert_eq!(reserve_from([port]), None, "TCP listener on {address}");
            } else {
                assert!(address.starts_with('['), "bind {address}");
            }
            if let Ok(socket) = UdpSocket::bind(address) {
                let port = socket.local_addr().expect("socket address").port();
                assert_eq!(reserve_from([port]), None, "UDP socket on {address}");
            }
        }
    }
}
