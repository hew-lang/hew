//! Private completion codes kept distinct from source panic and trap codes.

/// Cancellation of the invocation.
pub const HEW_FAULT_CANCELLED: i32 = -1;
/// An expired request deadline.
pub const HEW_FAULT_DEADLINE: i32 = -2;
/// Internal cancellation requested after another select call has completed.
/// Only the owning select drain may suppress this completion diagnostic.
pub(crate) const HEW_FAULT_RACE_LOST: i32 = -3;
/// Delivery completion used only by a compiled interceptor wrapper.
pub const HEW_FAULT_REFUSED: i32 = -4;
/// Token reason for cooperative cancellation caused by a fault in a fork.
/// Source code observes Cancelled until the scope collects the original fault.
pub(crate) const CHILD_FAULT_CANCELS_SCOPE: i32 = -5;
