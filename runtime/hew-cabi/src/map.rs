//! Hash identity metadata for descriptor-backed maps and sets.
//!
//! Keys and values use the shared value copy/drop descriptor.
//! A key adds borrowed hash/equality callbacks; neither callback owns its input.
//! Descriptors are copied into each collection at construction, so the caller
//! need not retain the descriptor storage.
//!
//! Successful transfer-in insertion transfers the value on vacant and occupied entries.
//! On callback failure, the receiver, incoming key and value stay with the caller.
//! Copy-in insertion always borrows both inputs. Callback faults pass unchanged
//! through the kernel, which never inspects or releases the opaque fault owner.
//! Status zero initializes result outputs and clears the fault output; nonzero
//! status leaves result outputs untouched and transfers the callback fault.
//! Successful transfer-in takes the key only when vacant; the caller retains
//! a duplicate key on replacement. Lookups borrow keys, and cloning lookups
//! produce independent values. Removal, replacement, clear and destruction release stored owners
//! through the value descriptor. A clone callback must roll back its own partial
//! output before returning failure.

use core::ffi::c_void;

pub use crate::value::{
    HewTypeOwnershipKind, HewValueCloneThunk, HewValueDropThunk, HewValueLayout,
};

/// The next action of a borrowed map or set probe. A caller may suspend while
/// computing the requested result; all operand storage stays borrowed until
/// the probe is committed or freed.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewMapProbeStatus {
    Ready = 0,
    NeedHash = 1,
    NeedEq = 2,
}

/// Caller-allocated storage for a borrowed map or set probe.
///
/// Defined once here so `hew-runtime` and codegen share the exact size and
/// alignment across native and `wasm32-wasip1` targets. Every probe lives in
/// its caller's frame (`alloca` / coroutine frame) or walk frame rather than a
/// heap pool; only a staged resize buffer (when `staged != 0`) is heap-owned
/// and released by commit or `hew_hashmap_probe_free`.
#[repr(C)]
#[derive(Debug)]
pub struct HewLayoutMapProbe {
    pub hash_state: u64,
    pub map: *mut c_void,
    pub key: *const c_void,
    pub entries: *mut u8,
    pub cap: usize,
    pub stride: usize,
    pub alignment: usize,
    pub rehash_next: usize,
    pub start: usize,
    pub index: usize,
    pub tombstone: usize,
    pub old_slot: usize,
    pub phase: u8,
    pub staged: u8,
    pub inserting: u8,
    pub found: u8,
    pub has_tombstone: u8,
    pub has_old_slot: u8,
    /// What an entry for `key` leaves in its slot, from the key's hash.
    pub tag: u8,
}

impl HewLayoutMapProbe {
    /// An unarmed empty probe slot; passing it to `hew_hashmap_probe_free` is a
    /// safe no-op.
    #[must_use]
    pub const fn empty() -> Self {
        Self {
            hash_state: 0,
            map: core::ptr::null_mut(),
            key: core::ptr::null(),
            entries: core::ptr::null_mut(),
            cap: 0,
            stride: 0,
            alignment: 0,
            rehash_next: 0,
            start: 0,
            index: 0,
            tombstone: 0,
            old_slot: 0,
            phase: 0,
            staged: 0,
            inserting: 0,
            found: 0,
            has_tombstone: 0,
            has_old_slot: 0,
            tag: 0,
        }
    }
}

/// Built-in synchronous key representation for `hew_hashmap_probe_ready`.
///
/// The direct probe hashes and compares keys with the exact same semantics as
/// the compiler's built-in `Scalar`, `String`, and `Bytes` key callbacks.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewMapDirectKeyKind {
    Bool = 1,
    Scalar1 = 2,
    Scalar2 = 3,
    Scalar4 = 4,
    Scalar8 = 5,
    String = 6,
    Bytes = 7,
}

impl HewMapDirectKeyKind {
    /// Decode a C ABI key-kind tag.
    #[must_use]
    pub const fn from_i32(raw: i32) -> Option<Self> {
        match raw {
            1 => Some(Self::Bool),
            2 => Some(Self::Scalar1),
            3 => Some(Self::Scalar2),
            4 => Some(Self::Scalar4),
            5 => Some(Self::Scalar8),
            6 => Some(Self::String),
            7 => Some(Self::Bytes),
            _ => None,
        }
    }
}

/// Hash a borrowed key's typed values, excluding padding bytes.
///
/// On entry `out` holds the state the hash starts from, normally
/// [`crate::hash_policy::HASH_STATE`]. A map that keys chosen to collide have
/// crowded starts from a secret state instead, so equal keys must hash alike
/// from every state. If a callback ignores the state, keys it gives the same
/// number still collide.
///
/// # Safety
/// The input must be valid for the key's concrete value descriptor. `out` and
/// `fault_out` must be writable. Status zero initializes `out` and leaves the
/// fault null. Nonzero status leaves `out` untouched and transfers an opaque
/// `HewFault` owner through `fault_out`. The callback must not unwind or longjmp.
pub type HewMapKeyHashThunk =
    unsafe extern "C" fn(key: *const c_void, out: *mut u64, fault_out: *mut *mut c_void) -> i32;

/// Compare two borrowed keys of the same concrete type.
///
/// # Safety
/// Both inputs must be valid for the key's concrete value descriptor. Output
/// and fault ownership follow [`HewMapKeyHashThunk`], with a Boolean result.
pub type HewMapKeyEqThunk = unsafe extern "C" fn(
    lhs: *const c_void,
    rhs: *const c_void,
    out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32;

/// A shared value protocol plus key identity callbacks.
///
/// Hash/equality callbacks serve synchronous C callers and may be absent when
/// a compiler drives the borrowed probe with resumable methods. Plain values
/// need no clone/drop callbacks. Owning values require a drop callback; copying
/// also requires a clone callback. Hashing and equality borrow the complete
/// value and never read padding or release its owners.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewMapKeyLayout {
    /// Size, alignment and semantic copy/drop protocol for the key value.
    pub value: HewValueLayout,
    /// Hash the borrowed key value.
    pub hash_fn: Option<HewMapKeyHashThunk>,
    /// Compare two borrowed key values.
    pub eq_fn: Option<HewMapKeyEqThunk>,
}

// ---------------------------------------------------------------------------
// Static layout descriptor symbols.
// ---------------------------------------------------------------------------
//
// `runtime/hew-runtime/src/layout_intrinsics.rs` defines `#[no_mangle] pub static`
// instances of `HewMapKeyLayout` / `HewValueLayout` for the supported
// types (`i32, i64, u32, u64, f32, f64, bool, char, string, bytes, unit`).
// Re-declaring them here as `extern "C"` statics lets codegen-rs and other
// back-ends take the address of the descriptor
// through the cabi surface without depending on hew-runtime directly.
//
// These are checker-visible artifacts and are linked by the
// `resolved_call_kernel_symbols` integration test. Keep the declarations in
// sync with the runtime definitions so missing symbols fail at link time.
//
// Float descriptors ship with `hash_fn = None` / `eq_fn = None`; callers must
// reject hashing or equality when those operations are unavailable.
//
// The layout-backed HashMap/HashSet path is supported on wasm32-wasip1.
// These descriptors are pure data, and codegen may take their
// addresses for wasm modules linked against the wasm runtime archive.

extern "C" {
    // ---- HewMapKeyLayout descriptors ----
    pub static hew_layout_key_i32: HewMapKeyLayout;
    pub static hew_layout_key_i64: HewMapKeyLayout;
    pub static hew_layout_key_u32: HewMapKeyLayout;
    pub static hew_layout_key_u64: HewMapKeyLayout;
    /// Fail-closed: `hash_fn = None` / `eq_fn = None` (DI-003).
    pub static hew_layout_key_f32: HewMapKeyLayout;
    /// Fail-closed: `hash_fn = None` / `eq_fn = None` (DI-003).
    pub static hew_layout_key_f64: HewMapKeyLayout;
    pub static hew_layout_key_bool: HewMapKeyLayout;
    pub static hew_layout_key_char: HewMapKeyLayout;
    pub static hew_layout_key_string: HewMapKeyLayout;
    pub static hew_layout_key_bytes: HewMapKeyLayout;

    // ---- HewValueLayout descriptors ----
    pub static hew_layout_val_i32: HewValueLayout;
    pub static hew_layout_val_i64: HewValueLayout;
    pub static hew_layout_val_u32: HewValueLayout;
    pub static hew_layout_val_u64: HewValueLayout;
    pub static hew_layout_val_f32: HewValueLayout;
    pub static hew_layout_val_f64: HewValueLayout;
    pub static hew_layout_val_bool: HewValueLayout;
    pub static hew_layout_val_char: HewValueLayout;
    pub static hew_layout_val_string: HewValueLayout;
    pub static hew_layout_val_bytes: HewValueLayout;
    /// Zero-size value descriptor for the `HashSet<T>` = `HashMap<T, ()>`
    /// pattern. `size = 0, align = 1` (the kernel admits ZST V only at
    /// `align == 1` — see `runtime/hew-runtime/src/hashmap.rs:980-983`).
    pub static hew_layout_val_unit: HewValueLayout;
}

/// All key-layout descriptor symbols exported by `hew-runtime`.
///
/// Stable order; consumed by `resolved_call_kernel_symbols.rs` and the
/// stdlib-catalog coverage gate to enumerate the expected ABI surface.
pub const KEY_LAYOUT_DESCRIPTOR_SYMBOLS: &[&str] = &[
    "hew_layout_key_i32",
    "hew_layout_key_i64",
    "hew_layout_key_u32",
    "hew_layout_key_u64",
    "hew_layout_key_f32",
    "hew_layout_key_f64",
    "hew_layout_key_bool",
    "hew_layout_key_char",
    "hew_layout_key_string",
    "hew_layout_key_bytes",
];

/// All value-layout descriptor symbols exported by `hew-runtime`.
pub const VAL_LAYOUT_DESCRIPTOR_SYMBOLS: &[&str] = &[
    "hew_layout_val_i32",
    "hew_layout_val_i64",
    "hew_layout_val_u32",
    "hew_layout_val_u64",
    "hew_layout_val_f32",
    "hew_layout_val_f64",
    "hew_layout_val_bool",
    "hew_layout_val_char",
    "hew_layout_val_string",
    "hew_layout_val_bytes",
    "hew_layout_val_unit",
];

#[cfg(test)]
mod tests {
    use super::*;

    // -- niche-optimization assertions (also exercised at compile time above) --

    #[test]
    fn option_hash_thunk_has_same_size_as_raw_fn_ptr() {
        // The compile-time const assert above already covers this; the test
        // makes the invariant visible in test output and catches dynamic
        // platforms where the const may not fire.
        assert_eq!(
            size_of::<Option<HewMapKeyHashThunk>>(),
            size_of::<HewMapKeyHashThunk>(),
            "Option<HewMapKeyHashThunk> must have the same size as HewMapKeyHashThunk \
             (fn-pointer niche optimisation)",
        );
    }

    #[test]
    fn option_eq_thunk_has_same_size_as_raw_fn_ptr() {
        assert_eq!(
            size_of::<Option<HewMapKeyEqThunk>>(),
            size_of::<HewMapKeyEqThunk>(),
            "Option<HewMapKeyEqThunk> must have the same size as HewMapKeyEqThunk \
             (fn-pointer niche optimisation)",
        );
    }

    #[test]
    fn option_drop_thunk_has_same_size_as_raw_fn_ptr() {
        assert_eq!(
            size_of::<Option<HewValueDropThunk>>(),
            size_of::<HewValueDropThunk>(),
            "Option<HewValueDropThunk> must have the same size as HewValueDropThunk \
             (fn-pointer niche optimisation)",
        );
    }

    #[test]
    fn option_clone_thunk_has_same_size_as_raw_fn_ptr() {
        assert_eq!(
            size_of::<Option<HewValueCloneThunk>>(),
            size_of::<HewValueCloneThunk>(),
            "Option<HewValueCloneThunk> must have the same size as HewValueCloneThunk \
             (fn-pointer niche optimisation)",
        );
    }

    #[test]
    fn hashmap_key_layout_embeds_the_shared_value_protocol() {
        assert_eq!(core::mem::offset_of!(HewMapKeyLayout, value), 0);
        assert_eq!(
            core::mem::offset_of!(HewMapKeyLayout, hash_fn),
            size_of::<HewValueLayout>(),
        );
        assert_eq!(
            core::mem::offset_of!(HewMapKeyLayout, eq_fn),
            size_of::<HewValueLayout>() + size_of::<HewMapKeyHashThunk>(),
        );
        assert_eq!(
            size_of::<HewMapKeyLayout>(),
            size_of::<HewValueLayout>()
                + size_of::<Option<HewMapKeyHashThunk>>()
                + size_of::<Option<HewMapKeyEqThunk>>()
        );
        assert_eq!(align_of::<HewMapKeyLayout>(), align_of::<HewValueLayout>());
    }

    // -- HewTypeOwnershipKind discriminant values (ABI contract) --

    #[test]
    fn hashmap_key_layout_ownership_kind_plain_discriminant() {
        // Plain must be 0: the C runtime default-initializes structs to zero;
        // a zero ownership_kind must mean "plain scalar / POD".
        assert_eq!(
            HewTypeOwnershipKind::Plain as u8,
            0,
            "Plain must be discriminant 0 for C interop (zero-init is Plain)",
        );
    }
}
