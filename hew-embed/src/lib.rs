//! The Hew compiler as a library: a project's source goes in, and a wasm side
//! module for `hew_runtime.wasm` comes out.
//!
//! Phone apps link this to compile lessons and playground programs offline,
//! and run the module in the system web view. Only LLVM's WebAssembly backend
//! is needed, and with the `lld` feature nothing starts another process.

mod ffi;
mod link;

use std::path::{Path, PathBuf};

use hew_codegen_rs::side_module::{bind_to_runtime, link_arguments, module_facts, ModuleFacts};
use hew_codegen_rs::{physical, OptLevel, PhysicalEmitOptions};
use hew_types::error::DiagChannel;
use hew_wasm::sandbox::{lower_project, Diagnostic};

const TRIPLE: &str = "wasm32-wasip1";

/// Compiles projects for one build of the shared runtime.
#[derive(Debug)]
pub struct Compiler {
    runtime: ModuleFacts,
    scratch: PathBuf,
}

/// What one compile produced.
#[derive(Debug)]
pub struct Compiled {
    pub diagnostics: Vec<Diagnostic>,
    /// The supplied `.hew` files the build read, the entry included.
    pub used_files: Vec<String>,
    /// Present only when no diagnostic is an error.
    pub module: Option<Vec<u8>>,
}

impl Compiler {
    /// Prepare a compiler for the runtime module `runtime`, writing
    /// intermediate files under the directory `scratch`.
    ///
    /// # Errors
    ///
    /// Returns a message when `runtime` is not a Hew runtime module.
    pub fn new(runtime: &[u8], scratch: &Path) -> Result<Self, String> {
        let runtime = module_facts(runtime)?;
        if runtime.identity.is_none() {
            return Err("this is not a Hew runtime module".to_string());
        }
        Ok(Self {
            runtime,
            scratch: scratch.to_path_buf(),
        })
    }

    /// Compile a JSON `{entry, files: [{path, source}]}` project.
    ///
    /// Mistakes in the program are diagnostics in the result.
    ///
    /// # Errors
    ///
    /// Returns a message when the compiler itself fails.
    pub fn compile(&self, project: &str) -> Result<Compiled, String> {
        // The frontend recurses with the program's nesting, and an app calls
        // from a worker thread with a small stack.
        stacker::grow(hew_compile::COMPILER_STACK_SIZE, || {
            self.compile_on_this_stack(project)
        })
    }

    fn compile_on_this_stack(&self, project: &str) -> Result<Compiled, String> {
        let target = hew_compile::SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, TRIPLE);
        let lowered = lower_project(project, target);
        let mut compiled = Compiled {
            diagnostics: lowered.diagnostics,
            used_files: lowered.resolved_files,
            module: None,
        };
        let Some(program) = lowered.program else {
            return Ok(compiled);
        };
        if program.semantics().module.entry_callable.is_none() {
            compiled.diagnostics.push(Diagnostic::from_codegen(
                "E_NO_MAIN",
                DiagChannel::User,
                "this program has no `fn main`, so there is nothing to run",
            ));
            return Ok(compiled);
        }
        let scalars =
            physical::target_scalars_for_triple(TRIPLE).map_err(|error| error.to_string())?;
        let module = match program.physical_plan().lower_for_target(&scalars) {
            Ok(module) => module,
            Err(error) => {
                compiled.diagnostics.push(Diagnostic::from_codegen(
                    "E_PHYSICAL_LOWERING",
                    DiagChannel::Limitation,
                    error.to_string(),
                ));
                return Ok(compiled);
            }
        };

        let scratch = tempfile::tempdir_in(&self.scratch)
            .map_err(|error| format!("cannot use {}: {error}", self.scratch.display()))?;
        let object = hew_codegen_rs::emit_physical_object(
            &module,
            &PhysicalEmitOptions {
                module_name: "program",
                out_dir: scratch.path(),
                target_triple: Some(TRIPLE),
                opt_level: OptLevel::O0,
                emit_llvm: false,
                address_sanitizer: false,
                debug_source: None,
                link_freestanding_wasm: false,
                build_info: None,
                debug_script_dir: None,
            },
        )
        .map_err(|error| error.to_string())?
        .wasm_obj_path
        .ok_or("the compiler wrote no object")?;
        let linked = scratch.path().join("program.wasm");
        let path = |path: &Path| {
            path.to_str()
                .map(str::to_owned)
                .ok_or("a path is not UTF-8")
        };
        link::wasm_ld(&link_arguments(&path(&object)?, &path(&linked)?))?;
        let side = std::fs::read(&linked).map_err(|error| error.to_string())?;
        compiled.module = Some(bind_to_runtime(side, &self.runtime)?);
        Ok(compiled)
    }
}
