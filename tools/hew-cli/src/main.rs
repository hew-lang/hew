//! The `hew` executable; the command line lives in the `hew_cli` library.

// Replaces `malloc` in this executable, for LLVM as well as for Rust. The
// compiler allocates and frees many small blocks on several threads at once.
#[cfg(target_os = "linux")]
extern crate libmimalloc_sys as _;

fn main() {
    hew_cli::main();
}
