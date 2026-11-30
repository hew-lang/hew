/// ABI-visible coroutine outcome. A yielded value is available until the
/// generator's next resume; every terminal outcome requires frame destruction.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CoroStatus {
    Pending = 0,
    Complete = 1,
    Fault = 2,
    Cancelled = 3,
    Yielded = 4,
}

impl CoroStatus {
    pub(crate) fn from_private_status(status: i32) -> Self {
        if status == 0 {
            Self::Complete
        } else if status == crate::fault::HEW_FAULT_CANCELLED {
            Self::Cancelled
        } else {
            Self::Fault
        }
    }
}
