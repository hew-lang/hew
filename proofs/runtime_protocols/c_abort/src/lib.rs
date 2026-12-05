//! C `abort` as the vector host links it. Kani ends a path that reaches the C
//! library's `abort` without reporting anything, but fails a harness that
//! calls `std::process::abort`. The host resolves the runtime's `libc::abort`
//! here, so an abort that bypasses `vec::abort_vector`, the checked rejection
//! every harness stubs, fails the harness that reaches it.

/// Terminate the process, as C `abort` does.
///
/// # Safety
/// None; `unsafe` matches the C declaration the runtime calls.
pub unsafe fn abort() -> ! {
    std::process::abort()
}
