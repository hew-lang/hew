//! From a constructed LLVM module to objects: optimization, the program's
//! tables and emission.
//!
//! Nothing here sees the physical MIR. What this stage needs of it beyond the
//! module is in [`Facts`], so the module, the facts and this crate's own code
//! decide the objects. [`super::objects::ObjectCache`] relies on that.

use std::path::Path;

use hew_types::timing::Phase;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::targets::{FileType, TargetMachine};

use super::units::Division;
use super::{symtab, transports, units};
use crate::llvm::{CodegenError, CodegenResult, OptLevel};
use crate::sanitizer::Sanitizer;

/// What this stage knows of the program besides its LLVM module. The `Debug`
/// form is part of an object's key in the cache.
#[derive(Debug)]
pub(super) struct Facts {
    pub(super) triple: String,
    pub(super) opt_level: OptLevel,
    pub(super) sanitizer: Option<Sanitizer>,
    pub(super) symtab: symtab::SymtabFacts,
    /// The node carriers to enable if the optimized program starts a node.
    pub(super) carriers: u8,
    /// A large program may become several objects.
    pub(super) divisible: bool,
    /// The program is a component of a host program.
    pub(super) hosted: bool,
    pub(super) reloadable: bool,
}

/// Emit `module` as the object at `object_path`, or return its division into
/// units when it is large. The caller can then free the module before it emits
/// those.
pub(super) fn emit_or_divide<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    machine: &TargetMachine,
    facts: &Facts,
    ll_path: Option<&Path>,
    object_path: Option<&Path>,
) -> CodegenResult<Option<Division>> {
    let wasm = facts.triple.starts_with("wasm");
    if facts.divisible {
        crate::llvm::drop_unreachable(module, machine)?;
        let hook = transports::call_hook(ctx, module)?;
        if let Some(division) = units::divide(module, facts.opt_level, hook.is_some()) {
            return Ok(Some(division));
        }
        if let Some(call) = hook {
            call.erase_from_basic_block();
        }
    }
    let phase = Phase::start("LLVM optimization");
    crate::llvm::run_module_pipeline(module, machine, facts.opt_level)?;
    drop(phase);
    if !facts.hosted && !wasm {
        if facts.reloadable {
            transports::register_all(ctx, module)?;
        } else {
            transports::register(ctx, module, facts.carriers)?;
        }
    }
    // The optimized callable order is complete here, including coroutine
    // parts. Capture it before instrumentation adds discardable helper bodies.
    let symbols = if wasm {
        None
    } else {
        Some(symtab::capture_layout(module)?)
    };
    if let Some(sanitizer) = facts.sanitizer {
        crate::sanitizer::instrument(module, machine, sanitizer)
            .map_err(CodegenError::FailClosed)?;
    }
    if let Some(symbols) = symbols {
        let rows = symtab::layout_rows(module, &facts.symtab, &symbols);
        symtab::emit_symtab(module, &facts.symtab, &rows)?;
    }
    if let Some(path) = ll_path {
        module
            .print_to_file(path)
            .map_err(|error| CodegenError::unwritable(path, error))?;
    }
    if let Some(path) = object_path {
        let _phase = Phase::start("LLVM object emission");
        machine
            .write_to_file(module, FileType::Object, path)
            .map_err(|error| CodegenError::unwritable(path, error))?;
    }
    Ok(None)
}
