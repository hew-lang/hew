//! Compile Hew source on the host or in a browser without LLVM.
//!
//! Construct a [`Compiler`] from the same runtime bytes the host will load.
//! [`Compiler::compile`] and [`Compiler::compile_project`] return a [`CompileResult`]
//! with the checker's diagnostics and, on success, a WASI side module.
//! Source positions are UTF-8 byte offsets in the named document.
use hew_codegen_rs::browser::{self, Runtime};
use hew_compile::{FrontendOptions, Session, SessionTarget};
use wasm_bindgen::prelude::*;

// The checker owns the wire format. Share its conversion without linking the
// editor or the sandbox VM into this package.
#[path = "../../hew-wasm/src/diagnostics.rs"]
mod diagnostics;
use diagnostics::frontend_diagnostic_to_wasm;
pub use diagnostics::{WasmDiagnostic as Diagnostic, WasmNote, WasmSpan};

#[cfg(target_arch = "wasm32")]
mod web;

/// Diagnostics are retained even when compilation succeeds.
pub struct CompileResult {
    pub diagnostics: Vec<Diagnostic>,
    pub bytes: Option<Vec<u8>>,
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

mod library {
    include!(concat!(env!("OUT_DIR"), "/std_sources.rs"));
}

/// A reusable compiler bound to the export table and build ID of one runtime.
#[wasm_bindgen]
pub struct Compiler {
    runtime: Runtime,
}
#[wasm_bindgen]
impl Compiler {
    #[wasm_bindgen(constructor)]
    pub fn new(runtime: &[u8]) -> Result<Self, String> {
        Ok(Self {
            runtime: Runtime::parse(runtime)?,
        })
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
        let bytes = match Self::documents(entry, paths, contents) {
            Err(message) => {
                diagnostics.push(refusal(entry, None, "frontend", message, None));
                None
            }
            Ok((main, opts)) => self.emit(entry, &main, &opts, &mut diagnostics),
        };
        // Expose the caller's paths, not the virtual directory used for imports.
        for diagnostic in &mut diagnostics {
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
        CompileResult { bytes, diagnostics }
    }

    fn documents(
        entry: &str,
        paths: Vec<String>,
        contents: Vec<String>,
    ) -> Result<(String, FrontendOptions), String> {
        if paths.len() != contents.len() {
            return Err("expected one source per path".into());
        }
        let mut documents = hew_compile::SourceSet::in_memory();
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
        let target = SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, browser::TRIPLE);
        let mut opts = FrontendOptions {
            target,
            check_recovered_parse: true,
            documents,
            project_dir: Some(root.into()),
            ..Default::default()
        };
        for root in opts.std_roots() {
            for (path, text) in library::STD_SOURCES {
                opts.documents
                    .insert(root.join(path.strip_prefix("./").unwrap_or(path)), *text);
            }
        }
        Ok((main.to_string_lossy().into_owned(), opts))
    }

    fn emit(
        &self,
        entry: &str,
        main: &str,
        opts: &FrontendOptions,
        diagnostics: &mut Vec<Diagnostic>,
    ) -> Option<Vec<u8>> {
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
        let output = match session.lower_program(&state.program, types) {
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
        match self.generate(entry, sources, types, output) {
            Ok(bytes) => Some(bytes),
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
                add_file(index, name, text)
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
