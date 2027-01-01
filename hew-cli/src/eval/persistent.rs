//! The engine that keeps the prompt's values: each line is compiled into a
//! module that one long-lived process loads and runs against them.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::time::Duration;

use hew_codegen_rs::physical::{emit_host_object, HostExport, PhysicalEmitOptions};
use hew_compile::live::frontend::{self, InputKind, LiveFrontend, PreparedInput};
use hew_live::session::{Execution, Fault};
use hew_types::session::SessionContents;
use serde_json::json;

use super::definitions::Value;
use super::outcome::EvalError;
use super::script::{Context, Script};
use super::worker::{Failure, Installation, Worker};

type Result<T, E = Box<dyn std::error::Error + Send + Sync>> = std::result::Result<T, E>;

#[derive(Debug)]
pub(super) enum StartError {
    /// This installation or host does not provide the persistent engine.
    Unavailable(&'static str),
    /// The persistent engine is available, but starting it failed.
    Failed(Box<dyn std::error::Error + Send + Sync>),
}

impl<E: Into<Box<dyn std::error::Error + Send + Sync>>> From<E> for StartError {
    fn from(error: E) -> Self {
        Self::Failed(error.into())
    }
}

/// While held, Ctrl-C at the terminal drops the line and not the prompt.
struct HeldInterrupts {
    #[cfg(unix)]
    signals: crate::signal::RunSignals,
    #[cfg(windows)]
    console: crate::process::ConsoleInterrupts,
}

impl HeldInterrupts {
    #[cfg_attr(
        windows,
        expect(clippy::unnecessary_wraps, reason = "only signals can refuse")
    )]
    fn install() -> std::result::Result<Self, String> {
        let held = Self {
            #[cfg(unix)]
            signals: crate::signal::RunSignals::install_interrupt()?,
            #[cfg(windows)]
            console: crate::process::ConsoleInterrupts::install(),
        };
        // One that stopped an earlier line says nothing about this one.
        held.arrived();
        Ok(held)
    }

    /// Whether one arrived since this was last asked.
    fn arrived(&self) -> bool {
        #[cfg(unix)]
        {
            self.signals.take().termination().is_some()
        }
        #[cfg(windows)]
        {
            self.console.take()
        }
    }
}

pub(super) struct Persistent {
    frontend: LiveFrontend,
    compiler: hew_compile::Session,
    installation: Installation,
    std_roots: Vec<PathBuf>,
    linker: hew_live::native::Linker,
    worker: Worker,
    /// Compiled lines, for as long as a value may need their code.
    artefacts: tempfile::TempDir,
    modules: BTreeMap<u64, PathBuf>,
    next_line: u64,
    timeout: Option<Duration>,
    /// Edited imports the author has been told about.
    outdated: BTreeSet<PathBuf>,
}

impl Persistent {
    /// # Errors
    /// Returns [`StartError::Unavailable`] when this installation or host
    /// cannot keep values, and [`StartError::Failed`] when starting an
    /// available persistent engine fails.
    pub fn start(
        context: &Context,
        directory: &Path,
        timeout: Option<Duration>,
        terminal: bool,
    ) -> std::result::Result<Self, StartError> {
        let target = crate::target::TargetSpec::from_requested(None)?;
        let runtime = crate::link::find_prompt_runtime(&target).map_err(|_| {
            StartError::Unavailable("its shared runtime is not installed beside the compiler")
        })?;
        let worker = std::env::current_exe()?
            .canonicalize()?
            .with_file_name(format!("hew-live-host{}", std::env::consts::EXE_SUFFIX));
        if !worker.is_file() {
            return Err(StartError::Unavailable(
                "hew-live-host is not installed beside the compiler",
            ));
        }
        let options = context
            .frontend_options()
            .map_err(|_| StartError::Unavailable("this host cannot run compiled code"))?;
        let artefacts = tempfile::Builder::new()
            .prefix("hew-eval-")
            .tempdir()
            .map_err(|error| format!("cannot create a temporary directory: {error}"))?;
        let installation = Installation {
            worker,
            runtime: runtime.into(),
            target: target.linker_triple(),
            terminal,
        };
        Ok(Self {
            std_roots: options.std_roots(),
            compiler: hew_compile::Session::from_frontend_options(&options),
            frontend: LiveFrontend::new(directory.canonicalize()?, options),
            linker: hew_live::native::Linker::new(
                crate::link::native_driver(&target)?,
                &installation.runtime,
            )?,
            worker: Worker::start(&installation)?,
            installation,
            artefacts,
            modules: BTreeMap::new(),
            next_line: 0,
            timeout,
            outdated: BTreeSet::new(),
        })
    }

    pub fn declare(&mut self, script: &Script, label: &str) -> Result<(), EvalError> {
        match script.declarations() {
            Some(declarations) => self.run(&declarations, InputKind::Declarations, label),
            None => Ok(()),
        }
    }

    /// Run a script's statements in order, up to the first that fails.
    pub fn execute(&mut self, script: &Script, label: &str) -> Result<(), EvalError> {
        script
            .body()
            .try_for_each(|(input, kind)| self.run(&input, kind, label))
    }

    /// Let later lines import what lies in `directories`.
    pub fn import_from(&mut self, directories: &[PathBuf]) {
        self.frontend.import_from(directories);
    }

    pub fn values(&self) -> Vec<Value> {
        self.frontend
            .bindings()
            .iter()
            .map(|binding| Value {
                name: binding.name.clone(),
                mutable: binding.mutable,
                ty: frontend::authored_names(&binding.ty.user_facing().to_string()),
                partly_moved: binding.contents != SessionContents::Full,
            })
            .collect()
    }

    /// The type `expression` would have on the next line, without running it.
    pub fn type_of(&mut self, expression: &str) -> Result<String, EvalError> {
        self.frontend
            .type_of(&self.compiler, expression)
            .map_err(refused)?
            .map(|ty| frontend::authored_names(&ty.user_facing().to_string()))
            .ok_or_else(|| EvalError::Message("this expression has no known type".into()))
    }

    pub fn clear(&mut self) -> Result<(), EvalError> {
        self.release("clear")?;
        self.outdated.clear();
        self.frontend.clear().map_err(refused)
    }

    /// Run every value's cleanup before the prompt ends.
    pub fn finish(&mut self) -> Result<(), EvalError> {
        self.release("quit")
    }

    fn release(&mut self, operation: &str) -> Result<(), EvalError> {
        let faults: Vec<Fault> = self
            .worker
            .request(&json!({ "op": operation }), "cleanup_faults", self.timeout)
            .or_else(|failure| self.recover(failure).map(|()| Vec::new()))?;
        faults.iter().for_each(render_fault);
        Ok(())
    }

    fn run(&mut self, input: &str, kind: InputKind, label: &str) -> Result<(), EvalError> {
        let interrupts = self
            .installation
            .terminal
            .then(HeldInterrupts::install)
            .transpose()
            .map_err(EvalError::Message)?;
        for file in self.frontend.outdated_imports() {
            if self.outdated.insert(file.to_owned()) {
                crate::diagnostic::emit_plain_diagnostic_line(&format!(
                    "note: `{}` changed after it was imported; this prompt uses the earlier text until `:clear`",
                    file.strip_prefix(self.frontend.directory()).unwrap_or(file).display()
                ));
            }
        }
        let prepared = self
            .frontend
            .prepare_labelled(&self.compiler, input, kind, label)
            .map_err(refused)?;
        crate::compile::render_frontend_diagnostics(&prepared.diagnostics);
        let line = self.next_line;
        self.next_line += 1;
        let entry = format!("submission_{line}");
        let (module, manifest) = self
            .compile(&prepared, &entry)
            .map_err(|error| EvalError::Message(error.to_string()))?;
        // The program has not started, so Ctrl-C only drops this line.
        if interrupts.as_ref().is_some_and(HeldInterrupts::arrived) {
            return Err(EvalError::Message("interrupted".into()));
        }
        let fault = self
            .run_module(prepared, line, &entry, &module, &manifest)
            .or_else(|failure| {
                self.recover(failure)?;
                Err(EvalError::Reported)
            })?;
        if let Some(fault) = fault {
            render_fault(&fault);
            if !(self.installation.terminal && label == frontend::PROMPT_LABEL) {
                eprintln!("hew:   while running {}", place(input, label));
            }
            return Err(EvalError::Reported);
        }
        Ok(())
    }

    fn run_module(
        &mut self,
        prepared: PreparedInput,
        line: u64,
        entry: &str,
        module: &Path,
        manifest: &hew_live::native::Manifest,
    ) -> Result<Option<Fault>, Failure> {
        let admitted = self.worker.request(
            &json!({ "op": "prepare", "id": line, "module": module, "manifest": manifest }),
            "generation",
            None,
        )?;
        self.modules.insert(admitted, module.to_owned());
        let execution: Execution = self.worker.request(
            &json!({
                "op": "execute",
                "id": line,
                "entry": entry,
                "slot_count": prepared.slot_count(),
            }),
            "execution",
            self.timeout,
        )?;
        let contents: Vec<_> = execution
            .slots
            .iter()
            .map(|slot| {
                if slot.initialized {
                    SessionContents::Full
                } else {
                    SessionContents::from_leaves(&slot.leaves)
                }
            })
            .collect();
        let replaced = self.frontend.commit(prepared, &contents)?;
        if !replaced.is_empty() {
            let faults: Vec<Fault> = self.worker.request(
                &json!({ "op": "release", "slots": replaced }),
                "cleanup_faults",
                self.timeout,
            )?;
            faults.iter().for_each(render_fault);
        }
        let unused: Vec<u64> =
            self.worker
                .request(&json!({ "op": "retire", "id": line }), "collected", None)?;
        for module in unused.iter().filter_map(|id| self.modules.remove(id)) {
            std::fs::remove_file(module)?;
        }
        Ok(execution.fault)
    }

    /// Say what became of a line that got no answer. When its process is gone,
    /// start another: the definitions stay and the values are lost.
    fn recover(&mut self, failure: Failure) -> Result<(), EvalError> {
        let what = match failure {
            Failure::Refused(error) => return Err(EvalError::Message(error.to_string())),
            Failure::TimedOut => format!(
                "error: evaluation timed out after {}",
                crate::process::format_timeout(self.timeout.unwrap_or_default())
            ),
            Failure::Ended(status) => describe_end(status),
        };
        let mut lost: Vec<_> = self
            .frontend
            .bindings()
            .iter()
            .map(|held| format!("`{}`", held.name))
            .collect();
        lost.sort();
        crate::diagnostic::emit_plain_diagnostic_line(&if lost.is_empty() {
            what
        } else {
            format!(
                "{what}\n  = note: values it held are gone: {}; definitions are kept",
                lost.join(", ")
            )
        });
        self.frontend.forget_values().map_err(refused)?;
        self.modules.clear();
        self.worker = Worker::start(&self.installation)
            .map_err(|error| EvalError::Message(error.to_string()))?;
        Ok(())
    }

    /// Why a line that uses a package's `[native]` code cannot be linked. A
    /// copy of that code in every line would give each its own C globals.
    fn needs_native_code(
        &self,
        prepared: &PreparedInput,
    ) -> Option<Box<dyn std::error::Error + Send + Sync>> {
        let inputs = crate::native_link::ProgramInputs::collect(
            &prepared.program,
            &prepared.path,
            &self.std_roots,
        )
        .ok()?;
        let (_, manifest) = inputs.native_packages().next()?;
        Some(
            format!(
                "the prompt cannot load the [native] code of package `{}`\n  \
                 = help: put these lines in a file and run `hew eval <file>`",
                manifest.package.name
            )
            .into(),
        )
    }

    fn compile(
        &self,
        prepared: &PreparedInput,
        entry: &str,
    ) -> Result<(PathBuf, hew_live::native::Manifest)> {
        let physical = crate::lower_session_to_physical(&prepared.live.output)
            .map_err(|_| "the line could not be compiled")?;
        let exports = [(prepared.live.output.compiled_roots()[0], entry)];
        let export = HostExport::new(&physical, &exports)?
            .with_live_code_ownership()
            .with_source_names(frontend::authored_names);
        let object = emit_host_object(
            &export,
            &PhysicalEmitOptions {
                module_name: entry,
                out_dir: self.artefacts.path(),
                target_triple: Some(&self.installation.target),
                opt_level: hew_codegen_rs::OptLevel::O0,
                emit_llvm: false,
                sanitizer: None,
                debug_source: None,
                link_freestanding_wasm: false,
                build_info: None,
                debug_script_dir: None,
            },
        )?
        .native_obj_path
        .ok_or("the line produced no code")?;
        let module = self.artefacts.path().join(format!("{entry}.module"));
        let manifest = self
            .linker
            .prepare(
                &object,
                &module,
                hew_compile::VERSION,
                &self.installation.target,
            )
            .map_err(|error| {
                if linker_missing_symbols(&error.to_string()) {
                    self.needs_native_code(prepared).unwrap_or(error)
                } else {
                    error
                }
            })?;
        std::fs::remove_file(object)?;
        Ok((module, manifest))
    }
}

fn linker_missing_symbols(error: &str) -> bool {
    error.starts_with("native generation link failed:")
        && (error.contains("undefined reference")
            || error.contains("undefined symbol")
            || error.contains("Undefined symbols")
            || error.contains("unresolved external symbol"))
}

fn describe_end(status: Option<std::process::ExitStatus>) -> String {
    let Some(status) = status else {
        return "the program ended".into();
    };
    if crate::process::interrupted(status) {
        return "interrupted".into();
    }
    let signal = crate::process::terminating_signal(status);
    match status.code() {
        // A failure that Windows raised is an exit code with its top bit set.
        Some(code) if code >= 0 => format!("the program exited with status {code}"),
        code => super::outcome::describe_runtime_failure(code.unwrap_or(1), signal),
    }
}

/// The first line of an input and, in a file, where it stands. A file's input
/// keeps its place with blank lines before it.
fn place(input: &str, label: &str) -> String {
    let (index, line) = input
        .lines()
        .enumerate()
        .find(|(_, line)| !line.trim().is_empty())
        .unwrap_or_default();
    let line = line.trim();
    if label == frontend::PROMPT_LABEL {
        format!("`{line}`")
    } else {
        format!("`{line}` at {label}:{}", index + 1)
    }
}

fn render_fault(fault: &Fault) {
    let message = fault.message.trim_end();
    if message.starts_with("hew: failure:") {
        eprintln!("{message}");
    } else {
        eprintln!("hew: failure: {message}");
    }
}

fn refused(error: frontend::Error) -> EvalError {
    match error {
        frontend::Error::Frontend(failure) => {
            if crate::compile::render_frontend_diagnostics(&failure.diagnostics).is_none() {
                return EvalError::Message(frontend::authored_names(&failure.to_string()));
            }
            EvalError::Reported
        }
        error @ frontend::Error::State(_) => EvalError::Message(error.to_string()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn linker_missing_symbols_matches_only_undefined_symbol_link_errors() {
        for missing in [
            "native generation link failed: ld: undefined reference to `tone_twice'\n",
            "native generation link failed: ld.lld: error: undefined symbol: tone_twice\n",
            "native generation link failed: Undefined symbols for architecture arm64:\n  \"_tone_twice\"",
            "native generation link failed: lld-link: error: unresolved external symbol tone_twice\n",
        ] {
            assert!(linker_missing_symbols(missing), "{missing}");
        }
        for other in [
            "No space left on device (os error 28)",
            "native generation link failed: clang: error: No space left on device\n",
            "undefined reference without linker prefix",
        ] {
            assert!(!linker_missing_symbols(other), "{other}");
        }
    }
}
