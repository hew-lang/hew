//! Ports for tests that have to know a port before anything listens on it.

use std::fs::{self, File, TryLockError};
use std::net::{Ipv4Addr, TcpListener, UdpSocket};
use std::sync::{Mutex, PoisonError};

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
        let tcp = TcpListener::bind((Ipv4Addr::LOCALHOST, port));
        let udp = UdpSocket::bind((Ipv4Addr::UNSPECIFIED, port));
        if tcp.is_ok() && udp.is_ok() {
            held.push(lock);
            return port;
        }
    }
    panic!("no test port is free in {PORTS:?}");
}

#[cfg(test)]
mod tests {
    use super::*;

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
}
