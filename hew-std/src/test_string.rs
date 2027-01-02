//! Managed string and `bytes` owners for direct standard-library tests.
use hew_cabi::string::{string_from_str, string_release, HewString};
#[cfg(not(target_family = "wasm"))]
use hew_runtime::bytes::{hew_bytes_drop, BytesTriple};

pub(crate) struct ManagedString(*mut HewString);

impl ManagedString {
    pub(crate) fn new(value: impl AsRef<str>) -> Self {
        Self(string_from_str(value.as_ref()))
    }

    pub(crate) fn as_ptr(&self) -> *const HewString {
        self.0
    }
}

impl Drop for ManagedString {
    fn drop(&mut self) {
        // SAFETY: this fixture owns one reference until the balancing release.
        unsafe { string_release(self.0) };
    }
}

#[cfg(not(target_family = "wasm"))]
pub(crate) struct ManagedBytes(BytesTriple);

#[cfg(not(target_family = "wasm"))]
impl ManagedBytes {
    pub(crate) fn new(value: impl AsRef<[u8]>) -> Self {
        Self(crate::managed_bytes::bytes_of(value.as_ref()))
    }

    pub(crate) fn owning(value: BytesTriple) -> Self {
        Self(value)
    }

    pub(crate) fn as_ptr(&self) -> *const BytesTriple {
        &raw const self.0
    }

    pub(crate) fn as_slice(&self) -> &[u8] {
        // SAFETY: this fixture keeps its value live while the slice is used.
        unsafe { crate::managed_bytes::bytes_view(self.as_ptr()) }
    }
}

#[cfg(not(target_family = "wasm"))]
impl Drop for ManagedBytes {
    fn drop(&mut self) {
        // SAFETY: this fixture owns one reference until the balancing release.
        unsafe { hew_bytes_drop(self.0.ptr) };
    }
}
