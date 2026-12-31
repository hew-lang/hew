//! Compile verified physical MIR to WASI using the shared Hew lowering.
//!
//! [`target_scalars`] supplies the layout for physical MIR. [`emit_side_module`]
//! checks imports and records the build ID from [`Runtime`]. Only ABI constants
//! from the build host cross into the web compiler.
//!
//! A distinct compilation unit keeps Cargo feature unification from changing
//! the native backend when a tool uses both compilers.
// The shared module's unit tests depend on LLVM's JIT. Cargo still sets
// cfg(test) when linting all targets, even with lib.test disabled. Test the
// web instantiation through hew-browser-compiler/tests/host.rs.
#![cfg(not(test))]

mod llvm {
    include!("../../hew-codegen-rs/src/common.rs");
}
#[expect(
    clippy::useless_conversion,
    reason = "inkwell distinguishes metadata operands and basic operands, the wasm IR aliases them"
)]
#[path = "../../hew-codegen-rs/src/physical/mod.rs"]
mod physical;
pub use inkwell::{Runtime, TRIPLE};
pub use llvm::CodegenError;
pub use physical::{emit_side_module, target_scalars, EmissionError};

// Only the ABI facts cross from the build host into the compiler.
extern crate self as hew_runtime;
include!(concat!(env!("OUT_DIR"), "/abi.rs"));
pub mod vec {
    pub use hew_cabi::value::HewTypeOwnershipKind;
}
