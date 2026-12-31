//! From a constructed LLVM module to objects: optimization, the program's
//! tables and emission.
//!
//! Nothing here sees the physical MIR. What this stage needs of it beyond the
//! module is in [`Facts`], so the module, the facts and this crate's own code
//! decide the objects. [`super::objects::ObjectCache`] relies on that.

use std::path::Path;
use std::sync::Arc;

use hew_types::timing::Phase;
use inkwell::context::Context;
use inkwell::module::Module;
use inkwell::targets::{FileType, TargetMachine};

use super::{symtab, transports, units, NativeUnits};
use crate::llvm::{CodegenError, CodegenResult, OptLevel};
use crate::sanitizer::Sanitizer;
use crate::store::Store;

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

/// Emit `module` as the object at `object_path`. A large one becomes several
/// units as well, which come from the store in `kept` if it holds them, and
/// is then of no further use.
pub(super) fn emit<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    machine: &TargetMachine,
    facts: &Facts,
    ll_path: Option<&Path>,
    object_path: Option<&Path>,
    kept: Option<(&Store, &str)>,
) -> CodegenResult<Option<Arc<NativeUnits>>> {
    let wasm = facts.triple.starts_with("wasm");
    if facts.reloadable {
        transports::register_all(ctx, module)?;
    }
    if let Some(path) = object_path.filter(|_| facts.divisible) {
        let _phase = Phase::start("LLVM units");
        crate::llvm::drop_unreachable(module, machine)?;
        let hook = if facts.reloadable {
            None
        } else {
            transports::call_hook(ctx, module)?
        };
        if let Some(units) = units::emit(module, facts, hook.is_some(), path, kept)? {
            return Ok(Some(units));
        }
        if let Some(call) = hook {
            call.erase_from_basic_block();
        }
    }
    super::verify_bounded(module)?;
    let phase = Phase::start("LLVM optimization");
    crate::llvm::run_module_pipeline(module, machine, facts.opt_level)?;
    drop(phase);
    if !facts.hosted && !facts.reloadable && !wasm {
        transports::register(ctx, module, facts.carriers)?;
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
