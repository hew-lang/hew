//! Canonical managed-payload facts shared by native and browser data values.

/// Canonical width of a retained string or collection handle.
pub const HANDLE_BYTES: u64 = 8;
/// Four-byte discriminant plus an eight-byte scalar or backing handle.
pub const NODE_BYTES: u64 = 12;
