//! LLVM object emission from verified physical MIR.
//!
//! Ownership and cleanup are explicit inputs, not backend inferences.

#[cfg(feature = "llvm")]
pub mod llvm;
#[cfg(feature = "llvm")]
pub mod physical;
#[cfg(feature = "llvm")]
pub(crate) mod sanitizer;
#[cfg(feature = "llvm")]
pub mod store;

#[cfg(feature = "llvm")]
pub use llvm::{
    entry_body_symbol_for_triple, native_emission_triple, CodegenError, EmitArtefacts, OptLevel,
};
#[cfg(feature = "llvm")]
pub use physical::{
    emit_physical_object, target_scalars_for_triple, validate_physical_codegen, DebugSource,
    PhysicalEmitOptions,
};
#[cfg(feature = "llvm")]
pub use sanitizer::Sanitizer;

#[cfg(feature = "browser")]
pub use hew_codegen_wasm as browser;
