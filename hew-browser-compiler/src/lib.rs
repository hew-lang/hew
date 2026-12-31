//! Compile Hew source on the host or in a browser without LLVM.
//!
//! Construct a [`Compiler`] from the same runtime bytes the host will load.
//! [`Compiler::compile`] and [`Compiler::compile_project`] return a [`CompileResult`]
//! with the checker's diagnostics and, on success, a WASI side module.
//! Source positions are UTF-8 byte offsets in the named document.
use hew_codegen_rs::browser::{self, Runtime};
use hew_compile::{FrontendOptions, Session, SessionTarget};
use wasm_bindgen::prelude::*;

use hew_wasm::diagnostics::frontend_diagnostic_to_wasm;
pub use hew_wasm::diagnostics::{WasmDiagnostic as Diagnostic, WasmNote, WasmSpan};

type Module = (Vec<u8>, Vec<Vec<hew_codec::property::Shape>>);

#[cfg(target_arch = "wasm32")]
mod tests;
#[cfg(target_arch = "wasm32")]
mod web;

/// Diagnostics are retained even when compilation succeeds.
pub struct CompileResult {
    pub diagnostics: Vec<Diagnostic>,
    pub bytes: Option<Vec<u8>>,
    /// The project files that a compiled program imports, without its entry.
    pub used_files: Vec<String>,
}

fn refusal(
    entry: &str,
    source: Option<&str>,
    phase: &'static str,
    message: String,
    span: Option<(usize, usize)>,
) -> Diagnostic {
    let (start, end) = span.unwrap_or_default();
    Diagnostic {
        source_hash: source.map(hew_analysis::code_actions::source_hash),
        source_module: Some(entry.into()),
        severity: "error".into(),
        phase,
        channel: if phase == "frontend" {
            "user"
        } else {
            "limitation"
        },
        kind: if phase == "frontend" {
            "ProjectError"
        } else {
            "CodegenError"
        }
        .into(),
        message,
        span: WasmSpan { start, end },
        start_offset: start,
        end_offset: end,
        fixes: vec![],
        suggestions: vec![],
        notes: vec![],
    }
}

/// A reusable compiler bound to the export table and build ID of one runtime.
#[wasm_bindgen]
pub struct Compiler {
    runtime: Runtime,
    // Contains only the fixed target and embedded sources. Each submission
    // gets a fresh document overlay and the frontend checks the std key.
    options: FrontendOptions,
}
#[wasm_bindgen]
impl Compiler {
    #[wasm_bindgen(constructor)]
    pub fn new(runtime: &[u8]) -> Result<Self, String> {
        let runtime = Runtime::parse(runtime)?;
        let target = SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, browser::TRIPLE);
        let mut opts = FrontendOptions {
            target,
            check_recovered_parse: true,
            documents: hew_compile::SourceSet::in_memory(),
            project_dir: Some("/project".into()),
            ..Default::default()
        };
        opts.embed_std(hew_wasm::embedded_standard_library());
        opts.use_std(|key| std::sync::Arc::new(hew_compile::CheckedStd::build(key)));
        Ok(Self {
            runtime,
            options: opts,
        })
    }

    /// Prepare the standard library and exercise the code generator before
    /// the first Run. Editor checks use 64-bit sandbox semantics, so they
    /// cannot prepare the compiler's 32-bit WASI library.
    pub fn warm_up(&self) {
        // An empty entry also lets the browser compile the lowering and
        // emission paths on first use. Discard the module without running it.
        drop(self.compile("fn main() {}"));
    }
}

impl Compiler {
    /// Compile a single document with the embedded standard library.
    pub fn compile(&self, source: &str) -> CompileResult {
        self.compile_project(
            "playground.hew",
            vec!["playground.hew".into()],
            vec![source.into()],
        )
    }
    /// Compile an entry and its sibling modules from a virtual project.
    pub fn compile_project(
        &self,
        entry: &str,
        paths: Vec<String>,
        contents: Vec<String>,
    ) -> CompileResult {
        let mut diagnostics = Vec::new();
        let mut used_files = Vec::new();
        let module = match self.documents(entry, paths, contents) {
            Err(message) => {
                diagnostics.push(refusal(entry, None, "frontend", message, None));
                None
            }
            Ok((main, opts)) => self.emit(entry, &main, &opts, &mut diagnostics, &mut used_files),
        };
        Self::relative_paths(&mut diagnostics);
        CompileResult {
            bytes: module.map(|m| m.0),
            diagnostics,
            used_files,
        }
    }

    fn relative_paths(diagnostics: &mut [Diagnostic]) {
        for diagnostic in diagnostics {
            for path in diagnostic.source_module.iter_mut().chain(
                diagnostic
                    .notes
                    .iter_mut()
                    .filter_map(|note| note.source_module.as_mut()),
            ) {
                if let Some(relative) = path.strip_prefix("/project/") {
                    *path = relative.to_owned();
                }
            }
        }
    }

    fn documents(
        &self,
        entry: &str,
        paths: Vec<String>,
        contents: Vec<String>,
    ) -> Result<(String, FrontendOptions), String> {
        if paths.len() != contents.len() {
            return Err("expected one source per path".into());
        }
        let mut opts = self.options.clone();
        let documents = &mut opts.documents;
        let root = std::path::Path::new("/project");
        for (p, text) in paths.into_iter().zip(contents) {
            if p.contains(['\\', ':', '\0'])
                || p.split('/').any(|c| matches!(c, "" | "." | ".."))
                || p.starts_with("std/")
            {
                return Err(format!("invalid project path {p}"));
            }
            let path = root.join(&p);
            if documents.get(&path).is_some() {
                return Err(format!("duplicate source {p}"));
            }
            documents.insert(path, text);
        }
        let main = root.join(entry);
        if !entry.ends_with(".hew") || documents.get(&main).is_none() {
            return Err(format!("missing Hew entry {entry}"));
        }
        Ok((main.to_string_lossy().into_owned(), opts))
    }

    fn emit(
        &self,
        entry: &str,
        main: &str,
        opts: &FrontendOptions,
        diagnostics: &mut Vec<Diagnostic>,
        used_files: &mut Vec<String>,
    ) -> Option<Module> {
        let state = hew_compile::run_document_frontend(main, opts);
        diagnostics.extend(
            state
                .diagnostics
                .into_iter()
                .map(frontend_diagnostic_to_wasm),
        );
        if diagnostics.iter().any(|d| d.severity == "error") {
            return None;
        }
        let Some((types, sources)) = state
            .typecheck_result
            .as_ref()
            .and_then(|checked| Some((checked.tco.as_ref()?, &checked.sources)))
        else {
            diagnostics.push(refusal(
                entry,
                None,
                "frontend",
                "frontend stopped before type checking".into(),
                None,
            ));
            return None;
        };
        let session = Session::from_frontend_options(opts);
        let output = match session.lower_program_with_sources(&state.program, types, Some(sources))
        {
            Ok(output) => output,
            Err(error) => {
                diagnostics.extend(
                    hew_compile::session_error_to_frontend(error, sources)
                        .into_iter()
                        .map(frontend_diagnostic_to_wasm),
                );
                return None;
            }
        };
        if opts.test_entry_selections.is_empty()
            && output.semantics().module.entry_callable.is_none()
        {
            diagnostics.push(Diagnostic {
                channel: "user",
                kind: "E_NO_MAIN".into(),
                suggestions: vec!["add `fn main() { ... }`".into()],
                ..refusal(
                    entry,
                    Some(sources.root().0),
                    "codegen",
                    format!("{entry} has no `fn main`, so it cannot be run as a program"),
                    None,
                )
            });
            return None;
        }
        let properties = output
            .semantics()
            .module
            .test_entries
            .iter()
            .map(|test| test.properties.clone())
            .collect();
        match self.generate(entry, sources, types, output) {
            Ok(bytes) => {
                // The map also names std, and lists a file once for each alias.
                let used: std::collections::BTreeSet<&str> = sources
                    .modules()
                    .values()
                    .filter_map(|(_, name)| name.strip_prefix("/project/"))
                    .filter(|name| *name != entry)
                    .collect();
                used_files.extend(used.into_iter().map(str::to_owned));
                Some((bytes, properties))
            }
            Err(error) => {
                let path = error.file.as_deref().unwrap_or(entry);
                let source = if path == entry {
                    Some(sources.root().0)
                } else {
                    opts.documents.get(std::path::Path::new(path))
                };
                diagnostics.push(refusal(path, source, "codegen", error.message, error.span));
                None
            }
        }
    }

    fn generate(
        &self,
        entry: &str,
        sources: &hew_compile::SourceSnapshot,
        types: &hew_types::TypeCheckOutput,
        output: hew_compile::SessionOutput,
    ) -> Result<Vec<u8>, browser::EmissionError> {
        let scalars = browser::target_scalars()?;
        // Virtual documents never open a host file. Give fault reports the exact
        // text admitted by this session, including the root document at index zero.
        let mut files = std::collections::BTreeMap::new();
        let mut add_file = |index, name: &str, text: &str| {
            files.entry(index).or_insert_with(|| {
                hew_mir::physical::PhysicalSourceFile::new(name.into(), name.into(), text)
            });
        };
        add_file(0, entry, sources.root().0);
        for (text, name) in sources.modules().values() {
            if let Some(index) = types
                .file_span_indices
                .path_index(std::path::Path::new(name))
            {
                add_file(index, name.strip_prefix("/project/").unwrap_or(name), text)
            }
        }
        let module = output
            .physical_plan()
            .with_sources(files)
            .lower_for_target(&scalars)
            .map_err(|e| browser::CodegenError::FailClosed(e.to_string()))?;
        browser::emit_side_module(&module, &self.runtime)
    }
}
