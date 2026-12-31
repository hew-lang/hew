//! Compile a Hew document to a position-independent WASI side module.
use hew_codegen_rs::browser::{self, Runtime};
use hew_compile::{DiagnosticPolicy, FrontendOptions, Session, SessionTarget};
use wasm_bindgen::prelude::*;

fn diagnostics(list: &[hew_compile::FrontendDiagnostic]) -> String {
    list.iter()
        .filter(|d| !hew_compile::is_warning_diagnostic(d))
        .map(|d| {
            let name = d.filename.as_deref().unwrap_or("main.hew");
            let pos = d
                .span()
                .map_or_else(String::new, |s| format!(":{}..{}", s.start, s.end));
            format!("{name}{pos}: {}: {}", d.code(), d.text())
        })
        .collect::<Vec<_>>()
        .join("\n")
}

mod library {
    include!(concat!(env!("OUT_DIR"), "/std_sources.rs"));
}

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
    pub fn compile(&self, source: &str) -> Result<Vec<u8>, String> {
        self.compile_project("main.hew", vec!["main.hew".into()], vec![source.into()])
    }
    /// Compile an entry and its sibling modules from a virtual project.
    pub fn compile_project(
        &self,
        entry: &str,
        paths: Vec<String>,
        contents: Vec<String>,
    ) -> Result<Vec<u8>, String> {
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
            target: target.clone(),
            documents,
            project_dir: Some(root.into()),
            ..Default::default()
        };
        opts.embed_std(library::STD_SOURCES);
        let state = hew_compile::run_document_frontend(&main.to_string_lossy(), &opts);
        let errors = diagnostics(&state.diagnostics);
        if !errors.is_empty() {
            return Err(errors);
        }
        let checked = state
            .typecheck_result
            .as_ref()
            .ok_or("frontend stopped before type checking")?;
        let types = checked.tco.as_ref().ok_or("type checking failed")?;
        let session = Session::new(target, DiagnosticPolicy::default());
        let output = session
            .lower_program_with_sources(&state.program, types, Some(&checked.sources))
            .map_err(|e| {
                diagnostics(&hew_compile::session_error_to_frontend(e, &checked.sources))
            })?;
        let scalars = browser::target_scalars().map_err(|e| e.to_string())?;
        // Virtual documents never open a host file. Give fault reports the exact
        // text admitted by this session, including the root document at index zero.
        let mut files = std::collections::BTreeMap::new();
        let mut add_file = |index, name: &str, text: &str| {
            files.entry(index).or_insert_with(|| {
                hew_mir::physical::PhysicalSourceFile::new(name.into(), name.into(), text)
            });
        };
        add_file(0, entry, checked.sources.root().0);
        for (text, name) in checked.sources.modules().values() {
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
            .map_err(|e| e.to_string())?;
        browser::emit_side_module(&module, &self.runtime).map_err(|e| e.to_string())
    }
}
