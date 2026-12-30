//! Same-build storage boundary for native interactive submissions.

use core::ffi::c_void;

use crate::host_error::HewError;
use crate::value::HewValueLayout;

/// Writable module global slot published by `hew-live` before calling
/// [`SYMBOL_INITIALIZE`] or any live submission entry point.
pub const SYMBOL_CODE_OWNER: &str = "HewLiveCodeOwner";
/// Optional same-build module initializer invoked after publishing
/// [`SYMBOL_CODE_OWNER`].
pub const SYMBOL_INITIALIZE: &str = "HewLiveInitialize";
/// Optional same-build module finalizer invoked before unloading the image.
pub const SYMBOL_FINALIZE: &str = "HewLiveFinalize";

/// Process-default runtime acquisition entry point.
pub const SYMBOL_RUNTIME_NEW: &str = "hew_runtime_new";
/// Process-default runtime release entry point.
pub const SYMBOL_RUNTIME_RELEASE: &str = "hew_runtime_release";
/// Public host error release entry point.
pub const SYMBOL_HOST_ERROR_RELEASE: &str = "hew_host_error_release";

/// Live-session slot storage allocator/lookup symbol.
pub const SYMBOL_SLOT_STORAGE: &str = "hew_live_slot_storage";
/// Live-session canonical leaf partition registration symbol.
pub const SYMBOL_SLOT_REGISTER: &str = "hew_live_slot_register";
/// Live-session slot revision bump symbol.
pub const SYMBOL_SLOT_CHANGED: &str = "hew_live_slot_changed";
/// Live-session slot occupancy query symbol.
pub const SYMBOL_SLOT_INITIALIZED: &str = "hew_live_slot_initialized";
/// Live-session slot leaf-count query symbol.
pub const SYMBOL_SLOT_LEAF_COUNT: &str = "hew_live_slot_leaf_count";
/// Live-session slot leaf-metadata query symbol.
pub const SYMBOL_SLOT_LEAF: &str = "hew_live_slot_leaf";
/// Live-session slot revision query symbol.
pub const SYMBOL_SLOT_REVISION: &str = "hew_live_slot_revision";
/// Live-session slot semantic release symbol.
pub const SYMBOL_SLOT_RELEASE: &str = "hew_live_slot_release";
/// Live-session output flush symbol.
pub const SYMBOL_OUTPUT_FLUSH: &str = "hew_live_output_flush";

/// Compiler-emitted module initializer/finalizer hook (`HewLiveInitialize` / `HewLiveFinalize`).
pub type LiveModuleHookFn = unsafe extern "C" fn();
/// Compiler-emitted live submission entry point.
pub type LiveEntryFn =
    unsafe extern "C" fn(session: *mut HewLiveSession, error: *mut *mut HewError) -> i32;

/// `hew_runtime_new` C ABI signature (parameterized by the runtime handle pointee).
pub type RuntimeNewFn<R = c_void> = unsafe extern "C" fn() -> *mut R;
/// `hew_runtime_release` C ABI signature (parameterized by the runtime handle pointee).
pub type RuntimeReleaseFn<R = c_void> = unsafe extern "C" fn(*mut R);
/// `hew_host_error_release` C ABI signature.
pub type HostErrorReleaseFn = unsafe extern "C" fn(*mut HewError);

/// `hew_live_slot_storage` C ABI signature.
pub type LiveSlotStorageFn = unsafe extern "C" fn(
    session: *mut HewLiveSession,
    index: usize,
    layout: *const HewValueLayout,
) -> *mut c_void;
/// `hew_live_slot_register` C ABI signature.
pub type LiveSlotRegisterFn = unsafe extern "C" fn(
    session: *mut HewLiveSession,
    index: usize,
    leaves: *const HewLiveLeaf,
    count: usize,
) -> *mut u8;
/// `hew_live_slot_changed` C ABI signature.
pub type LiveSlotChangedFn = unsafe extern "C" fn(session: *mut HewLiveSession, index: usize);
/// `hew_live_slot_initialized` C ABI signature.
pub type LiveSlotInitializedFn =
    unsafe extern "C" fn(session: *const HewLiveSession, index: usize) -> bool;
/// `hew_live_slot_leaf_count` C ABI signature.
pub type LiveSlotLeafCountFn =
    unsafe extern "C" fn(session: *const HewLiveSession, index: usize) -> usize;
/// `hew_live_slot_leaf` C ABI signature.
pub type LiveSlotLeafFn = unsafe extern "C" fn(
    session: *const HewLiveSession,
    index: usize,
    leaf: usize,
    length: *mut usize,
    initialized: *mut bool,
) -> *const u32;
/// `hew_live_slot_revision` C ABI signature.
pub type LiveSlotRevisionFn =
    unsafe extern "C" fn(session: *const HewLiveSession, index: usize) -> u64;
/// `hew_live_slot_release` C ABI signature.
pub type LiveSlotReleaseFn = unsafe extern "C" fn(
    session: *mut HewLiveSession,
    index: usize,
    error: *mut *mut HewError,
) -> i32;

/// `hew_live_output_flush` C ABI signature.
pub type LiveOutputFlushFn = unsafe extern "C" fn();

/// A host-owned array of individually typed persistent slots. Generated code
/// borrows this context for one exclusive submission; it never owns the array.
#[repr(C)]
#[derive(Debug)]
pub struct HewLiveSession {
    pub slots: *mut *mut c_void,
    pub len: usize,
}

/// One canonical leaf of a persistent place, supplied by physical MIR.
/// The registration call copies this borrowed metadata before execution begins.
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct HewLiveLeaf {
    pub storage: *mut c_void,
    pub layout: *const HewValueLayout,
    pub path: *const u32,
    pub path_len: usize,
}

const _: () = {
    let ptr = core::mem::size_of::<*mut c_void>();
    assert!(core::mem::size_of::<usize>() == ptr);
    assert!(core::mem::size_of::<HewLiveSession>() == 2 * ptr);
    assert!(core::mem::offset_of!(HewLiveSession, slots) == 0);
    assert!(core::mem::offset_of!(HewLiveSession, len) == ptr);

    assert!(core::mem::size_of::<HewLiveLeaf>() == 4 * ptr);
    assert!(core::mem::offset_of!(HewLiveLeaf, storage) == 0);
    assert!(core::mem::offset_of!(HewLiveLeaf, layout) == ptr);
    assert!(core::mem::offset_of!(HewLiveLeaf, path) == 2 * ptr);
    assert!(core::mem::offset_of!(HewLiveLeaf, path_len) == 3 * ptr);
};
