//! Shared C ABI helpers for Hew native package bindings.
//!
//! This crate provides the common types and functions that native Hew packages
//! need to implement `#[no_mangle] extern "C"` functions:
//!
//! - String conversion helpers (`malloc_cstring`, `str_to_malloc`, `cstr_to_str`)
//! - `HewValueLayout` and semantic value copy/drop callbacks
//! - `HewVec` type definitions and runtime ABI declarations
//! - `HewSink` construction helpers for custom sink implementations
//!
//! Native package authors depend on this crate; it gets compiled into each
//! package's staticlib. At link time, `hew_vec_*` symbols resolve against
//! `libhew_runtime.a`.

#[cfg(not(all(target_arch = "wasm32", target_os = "unknown")))]
pub mod cabi;
pub mod callable;
pub mod code;
pub mod coro;
pub mod hash_policy;
pub mod host_error;
pub mod live;
pub mod managed;
pub mod map;
pub mod mem;
pub mod node;
pub mod poll;
pub mod reload;
#[cfg(not(all(target_arch = "wasm32", target_os = "unknown")))]
pub mod sink;
pub mod string;
pub mod time;
pub mod value;
pub mod vec;
pub mod wasm_side;

/// wasm-ld arguments for an executable or component that calls Hew code.
/// The shadow stack must leave room above the runtime's recovery reserve.
/// Placing it first keeps a downward overflow away from static data.
pub const WASM_SHADOW_STACK_LINK_ARGS: [&str; 3] = ["-z", "stack-size=1048576", "--stack-first"];

/// The runtime's per-thread stack limit that every native Hew function's
/// entry check reads (HEW-SPEC-2026 §2.2). Defined by the runtime, shared by
/// every image a thread runs.
pub const STACK_LIMIT_SYMBOL: &str = "hew_stack_limit";

/// Returns the address of [`STACK_LIMIT_SYMBOL`] on the calling thread, for
/// code in another image that cannot name the thread-local.
pub const STACK_LIMIT_ACCESSOR: &str = "hew_stack_limit_slot";

/// The runtime's per-thread poll state ([`HewPoll`]) that a poll in an
/// ordinary native Hew function reads. Defined by the runtime, shared by
/// every image a thread runs.
pub const POLL_SYMBOL: &str = "hew_poll";

/// Layout of [`POLL_SYMBOL`]: the poll countdown, the count of open deferred
/// regions in ordinary functions, and the innermost resumable invocation.
#[repr(C)]
#[derive(Debug)]
pub struct HewPoll {
    pub budget: i32,
    pub suppressed: u32,
    pub state: *mut core::ffi::c_void,
}
