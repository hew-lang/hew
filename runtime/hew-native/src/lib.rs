// hew-native: umbrella crate that re-exports hew-runtime + the hew-std standard
// library as one archive or shared runtime image. Cargo handles deduplication
// of shared dependencies.
//
// The extern crate declarations force Cargo to link each crate's #[no_mangle]
// FFI symbols into the output archive.

extern crate hew_runtime;
extern crate hew_std;

// `std.observe` and the profiler report the storage this allocator counts.
#[global_allocator]
static GLOBAL: hew_runtime::profiler::allocator::ProfilingAllocator =
    hew_runtime::profiler::allocator::ProfilingAllocator;
