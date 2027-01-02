//! Hew standard library — the Rust-backed FFI surface for every `std` module.
//!
//! This crate contains the Rust-backed implementation for all std modules, so
//! the workspace builds one staticlib (`libhew_std.a`) and `hew-native` carries one
//! stdlib dependency. Each module keeps its own
//! `#[no_mangle]` C ABI symbols (`hew_json_*`, `hew_http_*`, `hew_calendar_*`, …) in
//! the shared global namespace; the linker's per-function dead-strip prunes
//! whichever modules a program does not reference, so consolidation is
//! symbol-transparent and per-program pruning is preserved.
//!
//! The compiler resolves stdlib modules by `.hew` path, not by crate, so the
//! `.hew` source tree and package manifests under `std/` are unchanged.

// Force-link hew-runtime so the linker can resolve the runtime `#[no_mangle]`
// symbols (`hew_vec_*`, `hew_bytes_*`, …) that hew-cabi declares as `extern "C"`,
// and so modules that use runtime Rust paths such as the DNS blocking pool
// resolve at compile time.
extern crate hew_runtime;

// ── WASM build surface ────────────────────────────────────────────────────
// Portable codecs need no host services. WASI also supplies clocks and
// entropy for the cryptographic and UUID modules. The network stack below
// depends on native socket and TLS libraries.

// encoding — wire codecs (wasm + native)
pub mod data_value;
mod managed_tree;

// pure-Rust / dependency-free modules (wasm + native)
pub mod base64;
pub mod csv;
pub mod hex;
pub mod log;
pub mod math;
pub mod mem;
pub mod mime;
pub mod random;
pub mod time;

// Pure-Rust codecs (wasm + native)
pub mod compress;
pub mod markdown;
pub mod msgpack;
pub mod protobuf;
pub mod xml;

// Host + WASI modules (wasm32-wasip1 has WASI clock/entropy; excluded on bare wasm32)
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod crypto;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod encrypt;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod jwt;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod password;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod sign;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod uuid;

// net (pure-Rust URL parser available on native + wasm)
pub mod url;

// ── Native-only modules ───────────────────────────────────────────────────

// net
#[cfg(not(target_family = "wasm"))]
pub mod dns;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
pub mod http;

#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
mod bind_addr;
#[cfg(any(not(target_family = "wasm"), target_os = "wasi"))]
mod managed_bytes;
#[cfg(not(target_family = "wasm"))]
mod network_runtime;
// Shared #[cfg(test)] scaffolding for the tls/smtp/quic actor-scoped
// last-error regression tests (#2659) — a single runtime-guard/actor-context
// helper reused by all three so their tests serialize on one process-global
// scheduler slot instead of racing on independent per-module locks.
#[cfg(all(test, target_os = "linux"))]
mod forked_child;
#[cfg(all(test, not(target_family = "wasm")))]
mod net_error_slot_test_support;
#[cfg(all(test, not(target_family = "wasm")))]
mod test_operation;
// The hew-std half of the `*_last_error` result-retention oracle (#2828) —
// establishes, per symbol, that the returned buffer is transferred to the
// caller rather than borrowed from storage this crate keeps. The hew-runtime
// half and the counterfactual live in
// `runtime/hew-runtime/tests/last_error_result_retention.rs`.
#[cfg(all(test, not(target_family = "wasm")))]
mod last_error_retention;
// Measured retention of native OS/I/O `-> string` exports.  This remains a
// family-specific oracle so the `*_last_error` suite retains its narrow slot
// semantics and the direct input-state witnesses stay legible.
#[cfg(all(test, not(target_family = "wasm")))]
mod os_io_string_retention;
#[cfg(not(target_family = "wasm"))]
pub mod quic;
#[cfg(not(target_family = "wasm"))]
pub mod smtp;
// R1/R2/R3 proofs for deterministic, no-I/O string producers. These are the
// executable authority for the corresponding `result-retention` rows.
#[cfg(not(target_family = "wasm"))]
mod socket_io;
#[cfg(all(test, not(target_family = "wasm")))]
mod string_result_retention;
#[cfg(not(target_family = "wasm"))]
pub mod tls;
#[cfg(not(target_family = "wasm"))]
pub mod websocket;
// Producer-specific R1/R2/R3 proofs for WebSocket message/error string
// results. Kept separate from the batch string/last-error family modules.
#[cfg(all(test, not(target_family = "wasm")))]
mod websocket_string_result_retention;

// text
pub mod regex;

#[cfg(test)]
mod test_string;
