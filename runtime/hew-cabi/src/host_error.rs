//! Shared error owners for the experimental public host API.
//! The public header exposes neither this representation nor private trap codes.

use crate::string::HewString;

/// The public text owner uses the canonical managed-string allocation.
pub type HewText = HewString;

/// Non-success error codes for [`HewError`], mirrored by `include/hew_host.h`.
///
/// Kept distinct from [`HostStatus`] so constructing a [`HewError`] with
/// [`HostStatus::Ok`] is rejected at compile time.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HostErrorCode {
    /// Input bytes are not UTF-8.
    InvalidUtf8 = 1,
    /// UTF-8 input is not a JSON document.
    InvalidJson = 2,
    /// An object does not contain the requested field.
    MissingField = 3,
    /// The value or field has the wrong JSON kind.
    WrongKind = 4,
    /// A value could not be encoded as JSON.
    EncodeError = 5,
    /// A compiled Hew call failed logically, without a foreign unwind.
    LogicalFault = 6,
    /// An asynchronous call is pending, already taken, or not releasable yet.
    InvalidState = 7,
}

/// Public status codes mirrored by `include/hew_host.h` and exercised by C clients.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HostStatus {
    /// Success, with no error owner.
    Ok = 0,
    /// Input bytes are not UTF-8.
    InvalidUtf8 = HostErrorCode::InvalidUtf8 as i32,
    /// UTF-8 input is not a JSON document.
    InvalidJson = HostErrorCode::InvalidJson as i32,
    /// An object does not contain the requested field.
    MissingField = HostErrorCode::MissingField as i32,
    /// The value or field has the wrong JSON kind.
    WrongKind = HostErrorCode::WrongKind as i32,
    /// A value could not be encoded as JSON.
    EncodeError = HostErrorCode::EncodeError as i32,
    /// A compiled Hew call failed logically, without a foreign unwind.
    LogicalFault = HostErrorCode::LogicalFault as i32,
    /// An asynchronous call is pending, already taken, or not releasable yet.
    InvalidState = HostErrorCode::InvalidState as i32,
}

impl From<HostErrorCode> for HostStatus {
    fn from(code: HostErrorCode) -> Self {
        match code {
            HostErrorCode::InvalidUtf8 => Self::InvalidUtf8,
            HostErrorCode::InvalidJson => Self::InvalidJson,
            HostErrorCode::MissingField => Self::MissingField,
            HostErrorCode::WrongKind => Self::WrongKind,
            HostErrorCode::EncodeError => Self::EncodeError,
            HostErrorCode::LogicalFault => Self::LogicalFault,
            HostErrorCode::InvalidState => Self::InvalidState,
        }
    }
}

impl TryFrom<HostStatus> for HostErrorCode {
    type Error = ();

    fn try_from(status: HostStatus) -> Result<Self, Self::Error> {
        match status {
            HostStatus::Ok => Err(()),
            HostStatus::InvalidUtf8 => Ok(Self::InvalidUtf8),
            HostStatus::InvalidJson => Ok(Self::InvalidJson),
            HostStatus::MissingField => Ok(Self::MissingField),
            HostStatus::WrongKind => Ok(Self::WrongKind),
            HostStatus::EncodeError => Ok(Self::EncodeError),
            HostStatus::LogicalFault => Ok(Self::LogicalFault),
            HostStatus::InvalidState => Ok(Self::InvalidState),
        }
    }
}

const _: () = {
    assert!(HostStatus::Ok as i32 == 0);
    assert!(HostErrorCode::InvalidUtf8 as i32 == 1);
    assert!(HostErrorCode::InvalidJson as i32 == 2);
    assert!(HostErrorCode::MissingField as i32 == 3);
    assert!(HostErrorCode::WrongKind as i32 == 4);
    assert!(HostErrorCode::EncodeError as i32 == 5);
    assert!(HostErrorCode::LogicalFault as i32 == 6);
    assert!(HostErrorCode::InvalidState as i32 == 7);
};

/// An opaque, independent error owner. Release with the host API, never `free`.
#[derive(Debug)]
pub struct HewError {
    code: HostErrorCode,
    message: String,
}

impl HewError {
    /// Construct an owned diagnostic with a statically non-success error code.
    #[must_use]
    pub fn new(code: HostErrorCode, message: impl Into<String>) -> Self {
        Self {
            code,
            message: message.into(),
        }
    }

    /// The stable non-success host error code.
    #[must_use]
    pub fn error_code(&self) -> HostErrorCode {
        self.code
    }

    /// The stable host status corresponding to this error.
    #[must_use]
    pub fn status(&self) -> HostStatus {
        self.code.into()
    }

    /// The stable host status, independent of private runtime trap codes.
    #[must_use]
    pub fn code(&self) -> i32 {
        self.code as i32
    }

    /// Borrow all diagnostic bytes, including embedded NUL and newlines.
    #[must_use]
    pub fn message(&self) -> &str {
        &self.message
    }

    /// Transfer this independent owner to a foreign caller.
    #[must_use]
    pub fn into_raw(self) -> *mut Self {
        Box::into_raw(Box::new(self))
    }
}

/// Validate a borrowed pointer-plus-length UTF-8 input, accepting null + zero.
///
/// # Errors
/// Returns an independently owned `InvalidUtf8` error for malformed UTF-8.
///
/// # Safety
/// Nonempty inputs name readable storage of `len <= isize::MAX` bytes, live
/// throughout the returned borrow. Empty inputs need no readable storage.
pub unsafe fn read_utf8<'a>(data: *const u8, len: usize) -> Result<&'a str, HewError> {
    let bytes = if len == 0 {
        &[]
    } else {
        // SAFETY: the caller establishes a live, bounded byte range.
        unsafe { std::slice::from_raw_parts(data, len) }
    };
    std::str::from_utf8(bytes)
        .map_err(|err| HewError::new(HostErrorCode::InvalidUtf8, err.to_string()))
}

/// Publish exactly one result or error owner through distinct empty output slots.
///
/// # Safety
/// `out` and `error` name distinct writable, initially null pointer slots which
/// do not overlap any live input. A successful result contains a non-null owner.
pub unsafe fn publish<T>(
    result: Result<*mut T, HewError>,
    out: *mut *mut T,
    error: *mut *mut HewError,
) -> i32 {
    // SAFETY: the caller supplies distinct writable pointer slots.
    unsafe {
        *out = std::ptr::null_mut();
        *error = std::ptr::null_mut();
    }
    match result {
        Ok(value) => {
            // SAFETY: out is a writable empty slot, receiving one owner.
            unsafe {
                *out = value;
            }
            HostStatus::Ok as i32
        }
        Err(failure) => {
            let code = failure.code();
            // SAFETY: error is a writable empty slot, receiving one owner.
            unsafe {
                *error = failure.into_raw();
            }
            code
        }
    }
}

/// Publish a mutation outcome without manufacturing a value owner.
///
/// # Safety
/// `error` is a writable initially null pointer slot, disjoint from inputs.
pub unsafe fn publish_unit(result: Result<(), HewError>, error: *mut *mut HewError) -> i32 {
    // SAFETY: the caller supplies a writable empty error slot.
    unsafe {
        *error = std::ptr::null_mut();
    }
    match result {
        Ok(()) => HostStatus::Ok as i32,
        Err(failure) => {
            let code = failure.code();
            // SAFETY: the caller supplies a writable empty error slot.
            unsafe {
                *error = failure.into_raw();
            }
            code
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn host_error_codes_are_nonzero_and_round_trip_with_host_status() {
        let all = [
            HostErrorCode::InvalidUtf8,
            HostErrorCode::InvalidJson,
            HostErrorCode::MissingField,
            HostErrorCode::WrongKind,
            HostErrorCode::EncodeError,
            HostErrorCode::LogicalFault,
            HostErrorCode::InvalidState,
        ];
        for code in all {
            assert_ne!(code as i32, HostStatus::Ok as i32);
            let status: HostStatus = code.into();
            assert_eq!(status as i32, code as i32);
            assert_eq!(HostErrorCode::try_from(status), Ok(code));
            let err = HewError::new(code, "diagnostic");
            assert_eq!(err.error_code(), code);
            assert_eq!(err.status(), status);
            assert_eq!(err.code(), code as i32);
            assert_eq!(err.message(), "diagnostic");
        }
        assert_eq!(HostErrorCode::try_from(HostStatus::Ok), Err(()));
    }

    #[test]
    fn read_utf8_accepts_null_empty_and_rejects_malformed_bytes() {
        // SAFETY: len == 0 requires no readable storage.
        assert_eq!(unsafe { read_utf8(std::ptr::null(), 0) }.unwrap(), "");
        let valid = "hé\0雪";
        // SAFETY: valid slice is live for the call.
        let parsed = unsafe { read_utf8(valid.as_ptr(), valid.len()) }.unwrap();
        assert_eq!(parsed, valid);
        let invalid = [0xff_u8];
        // SAFETY: invalid slice is live for the call.
        let err = unsafe { read_utf8(invalid.as_ptr(), invalid.len()) }.unwrap_err();
        assert_eq!(err.error_code(), HostErrorCode::InvalidUtf8);
        assert_eq!(err.code(), HostStatus::InvalidUtf8 as i32);
    }

    #[test]
    fn publish_and_publish_unit_transfer_exactly_one_owner() {
        let mut value = 42_u8;
        let mut out: *mut u8 = std::ptr::null_mut();
        let mut error: *mut HewError = std::ptr::null_mut();
        // SAFETY: out and error are distinct writable pointer slots.
        let ok_status = unsafe { publish(Ok(&raw mut value), &raw mut out, &raw mut error) };
        assert_eq!(ok_status, HostStatus::Ok as i32);
        assert_eq!(out, &raw mut value);
        assert!(error.is_null());

        // SAFETY: out and error are distinct writable pointer slots.
        let err_status = unsafe {
            publish::<u8>(
                Err(HewError::new(HostErrorCode::InvalidState, "not ready")),
                &raw mut out,
                &raw mut error,
            )
        };
        assert_eq!(err_status, HostStatus::InvalidState as i32);
        assert!(out.is_null());
        assert!(!error.is_null());
        // SAFETY: publish transferred one freshly boxed HewError owner.
        let owned = unsafe { Box::from_raw(error) };
        assert_eq!(owned.error_code(), HostErrorCode::InvalidState);
        assert_eq!(owned.message(), "not ready");

        error = std::ptr::null_mut();
        // SAFETY: error is a writable pointer slot.
        let unit_ok = unsafe { publish_unit(Ok(()), &raw mut error) };
        assert_eq!(unit_ok, HostStatus::Ok as i32);
        assert!(error.is_null());

        // SAFETY: error is a writable pointer slot.
        let unit_err = unsafe {
            publish_unit(
                Err(HewError::new(HostErrorCode::LogicalFault, "fault")),
                &raw mut error,
            )
        };
        assert_eq!(unit_err, HostStatus::LogicalFault as i32);
        assert!(!error.is_null());
        // SAFETY: publish_unit transferred one freshly boxed HewError owner.
        let owned = unsafe { Box::from_raw(error) };
        assert_eq!(owned.error_code(), HostErrorCode::LogicalFault);
        assert_eq!(owned.message(), "fault");
    }
}
