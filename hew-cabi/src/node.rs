//! Status codes for the native Node lifecycle boundary.

/// Unix domain sockets.
pub const UNIX: u8 = 1;
/// TCP streams.
pub const TCP: u8 = 2;
/// QUIC connections.
pub const QUIC: u8 = 4;
/// All supported native node carriers.
pub const ALL: u8 = UNIX | TCP | QUIC;

/// The native carrier selected by one concrete endpoint scheme.
#[must_use]
pub fn carrier(name: &str) -> Option<u8> {
    match name {
        "unix" => Some(UNIX),
        "tcp" => Some(TCP),
        "quic" => Some(QUIC),
        _ => None,
    }
}

/// Parse an explicit build ceiling or deployment restriction. Reject the
/// whole set if any member is unknown, empty or repeated.
#[must_use]
pub fn transports(value: &str) -> Option<u8> {
    match value {
        "all" => Some(ALL),
        "none" => Some(0),
        list => list.split(',').try_fold(0, |mask, name| {
            let bit = carrier(name)?;
            (mask & bit == 0).then_some(mask | bit)
        }),
    }
}

/// Failure returned by a Node lifecycle operation; success is zero.
#[repr(i32)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NodeFailure {
    /// The supplied configuration or endpoint URI is invalid.
    Config = -1,
    /// The local identity, session journal, cluster enrolment, or workload policy is invalid.
    Key = -2,
    /// The peer could not be reached or has no active authenticated session.
    Unreachable = -3,
    /// The node or peer refused the operation.
    Refused = -4,
    /// The requested transport carrier is disabled or unavailable on this node.
    TransportUnavailable = -5,
    /// A node is already active in this process.
    AlreadyRunning = -6,
    /// No node is currently active in this process.
    NotRunning = -7,
    /// Binding a configured listener endpoint failed.
    BindFailed = -8,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn transport_ceiling_is_an_exact_set() {
        assert_eq!(transports("tcp,unix"), Some(TCP | UNIX));
        assert_eq!(transports("quic,tcp,unix"), Some(ALL));
        assert_eq!(transports("none"), Some(0));
        for bad in [
            "",
            "auto",
            "local",
            "network",
            "tcp,",
            "tcp,tcp",
            "all,tcp",
            "unix,unknown",
        ] {
            assert_eq!(transports(bad), None);
        }
    }
}
