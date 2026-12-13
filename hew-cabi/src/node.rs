//! Status codes for the native Node lifecycle boundary.

/// Permission to open Unix domain node sockets.
pub const LOCAL: u8 = 1;
/// Permission to open TCP and QUIC node sockets.
pub const NETWORK: u8 = 2;
/// All native node carriers.
pub const ALL: u8 = LOCAL | NETWORK;

/// Failure returned by a Node lifecycle operation; success is zero.
#[repr(i32)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NodeFailure {
    /// The supplied configuration is invalid.
    Config = -1,
    /// The local identity or its cluster enrolment is invalid.
    Key = -2,
    /// The peer could not be reached.
    Unreachable = -3,
    /// The node or peer refused the operation.
    Refused = -4,
}
