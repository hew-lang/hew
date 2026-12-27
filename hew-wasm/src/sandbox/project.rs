//! Named browser documents enter the same frontend as a single editor buffer.

use std::collections::BTreeSet;
use std::path::{Component, Path, PathBuf};

use serde::{Deserialize, Serialize};

use super::{compile_from_semantics, lower_source, CompileError, CompileOutput, Diagnostic};

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Project {
    entry: String,
    files: Vec<SourceFile>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct SourceFile {
    path: String,
    source: String,
}

/// A compiled project and its entry-inclusive, sorted source dependency closure.
#[derive(Debug, Serialize)]
pub struct ProjectCompileOutput {
    #[serde(flatten)]
    pub output: CompileOutput,
    pub resolved_files: Vec<String>,
}

fn package_path(path: &str) -> bool {
    !path.contains('\\')
        && !path.contains(':')
        && !path
            .split('/')
            .any(|part| part.is_empty() || matches!(part, "." | ".."))
        && path != "std.hew"
        && !path.starts_with("std/")
        && !Path::new(path).components().any(|part| {
            matches!(
                part,
                Component::Prefix(_) | Component::RootDir | Component::ParentDir
            )
        })
}

fn invalid(message: impl Into<String>) -> ProjectCompileOutput {
    ProjectCompileOutput {
        output: CompileOutput {
            diagnostics: vec![Diagnostic::profile_error(0..0, "invalid_project", message)],
            bytecode: None,
        },
        resolved_files: Vec::new(),
    }
}

/// An admitted project: its entry, and frontend options holding its files.
struct Opened {
    root: PathBuf,
    entry: String,
    supplied: BTreeSet<String>,
    documents: hew_compile::SourceSet,
}

impl Opened {
    fn parse(request: &str) -> Result<Self, String> {
        let project: Project = serde_json::from_str(request)
            .map_err(|error| format!("invalid project request: {error}"))?;
        if !package_path(&project.entry)
            || Path::new(&project.entry)
                .extension()
                .is_none_or(|ext| ext != "hew")
        {
            return Err(
                "entry must be a canonical package-relative .hew path outside std/".to_string(),
            );
        }
        // Native package membership consumes absolute source identities. This root
        // exists only in the source set; no directory or host file is accessed.
        let root = std::env::current_dir()
            .unwrap_or_else(|_| PathBuf::from("/"))
            .join(".hew-browser-project");
        let mut supplied = BTreeSet::new();
        let mut documents = hew_compile::SourceSet::in_memory();
        for file in &project.files {
            if !package_path(&file.path) {
                return Err(format!("invalid project source path: {}", file.path));
            }
            if !supplied.insert(file.path.clone()) {
                return Err(format!("duplicate project source path: {}", file.path));
            }
            documents.insert(root.join(&file.path), &file.source);
        }
        if !supplied.contains(&project.entry) {
            return Err("project entry is absent from files".to_string());
        }
        Ok(Self {
            root,
            entry: project.entry,
            supplied,
            documents,
        })
    }

    fn entry_path(&self) -> PathBuf {
        self.root.join(&self.entry)
    }

    fn source(&self) -> &str {
        self.documents
            .get(&self.entry_path())
            .expect("an admitted project holds its entry")
    }

    fn options(&self, target: hew_compile::SessionTarget) -> hew_compile::FrontendOptions {
        hew_compile::FrontendOptions {
            target,
            documents: self.documents.clone(),
            project_dir: Some(self.root.clone()),
            ..Default::default()
        }
    }

    fn relative_diagnostics(&self, diagnostics: &mut [Diagnostic]) {
        for diagnostic in diagnostics {
            if let Some(identity) = &mut diagnostic.source_module {
                project_identity(identity, &self.root);
            }
            for note in &mut diagnostic.notes {
                if let Some(identity) = &mut note.source_module {
                    project_identity(identity, &self.root);
                }
            }
        }
    }

    /// The supplied `.hew` files the frontend read, the entry included.
    fn resolved_files(
        &self,
        inputs: Vec<hew_types::compile_time::CompilationInput>,
    ) -> Vec<String> {
        let mut resolved = BTreeSet::from([self.entry.clone()]);
        for input in inputs.into_iter().filter(|input| input.sha256.is_some()) {
            let path = input.path.strip_prefix(&self.root).unwrap_or(&input.path);
            let path = path.to_string_lossy().replace('\\', "/");
            if Path::new(&path).extension().is_some_and(|ext| ext == "hew")
                && self.supplied.contains(&path)
            {
                resolved.insert(path);
            }
        }
        resolved.into_iter().collect()
    }
}

/// A project taken through the frontend and ownership SIR for one target.
#[derive(Debug)]
pub struct LoweredProject {
    pub diagnostics: Vec<Diagnostic>,
    pub resolved_files: Vec<String>,
    /// Present only when no diagnostic is an error.
    pub program: Option<hew_compile::SessionOutput>,
}

/// Lower the project [`compile_project_to_sandbox_bytecode`] accepts, for
/// `target` instead of the sandbox VM.
#[must_use]
pub fn lower_project(request: &str, target: hew_compile::SessionTarget) -> LoweredProject {
    let project = match Opened::parse(request) {
        Ok(project) => project,
        Err(message) => {
            return LoweredProject {
                diagnostics: vec![Diagnostic::profile_error(0..0, "invalid_project", message)],
                resolved_files: Vec::new(),
                program: None,
            }
        }
    };
    // A fault names a file as the project does, not by the invented root.
    let mut paths = hew_compile::SourcePathPolicy::default();
    paths.insert(&project.root, Path::new(""));
    let _scope = paths.enter();
    let mut lowered = lower_source(
        project.source(),
        &project.entry_path().to_string_lossy(),
        project.options(target),
    );
    project.relative_diagnostics(&mut lowered.diagnostics);
    LoweredProject {
        diagnostics: lowered.diagnostics,
        resolved_files: project.resolved_files(lowered.inputs),
        program: lowered.program.map(|(output, _)| output),
    }
}

/// Compile a JSON `{entry, files: [{path, source}]}` project in isolation.
///
/// Files use canonical package-relative paths; the entry is a `.hew` source.
/// Manifests and other UTF-8 inputs use the native frontend's input authority.
/// The compiler's embedded
/// standard library retains its source identity; supplied files cannot replace it.
/// `resolved_files` includes supplied `.hew` sources read by the canonical frontend.
///
/// # Errors
/// Returns an internal error if verified semantics cannot be serialized.
pub fn compile_project_to_sandbox_bytecode(
    request: &str,
    profile: Option<&str>,
) -> Result<ProjectCompileOutput, CompileError> {
    let project = match Opened::parse(request) {
        Ok(project) => project,
        Err(message) => return Ok(invalid(message)),
    };
    let (mut output, admitted_inputs) = compile_from_semantics(
        project.source(),
        profile,
        &project.entry_path().to_string_lossy(),
        project.options(hew_compile::SessionTarget::browser()),
        &mut Vec::new(),
        None,
    )?;
    if let Some(package) = &mut output.bytecode {
        for site in &mut package.source_sites {
            project_identity(&mut site.file, &project.root);
        }
    }
    project.relative_diagnostics(&mut output.diagnostics);
    Ok(ProjectCompileOutput {
        output,
        resolved_files: project.resolved_files(admitted_inputs),
    })
}

fn project_identity(identity: &mut String, root: &Path) {
    if let Ok(relative) = Path::new(identity).strip_prefix(root) {
        *identity = relative.to_string_lossy().replace('\\', "/");
    }
}

/// Compile named browser documents through the canonical source graph.
///
/// # Panics
/// Panics if the compiler output cannot be serialized as JSON.
#[must_use]
#[allow(
    clippy::needless_pass_by_value,
    reason = "wasm-bindgen owns optional JS strings"
)]
#[wasm_bindgen::prelude::wasm_bindgen(js_name = compileProjectToSandboxBytecode)]
pub fn compile_project_to_sandbox_bytecode_js(request: &str, profile: Option<String>) -> String {
    match compile_project_to_sandbox_bytecode(request, profile.as_deref()) {
        Ok(output) => serde_json::to_string(&output).expect("project output is serializable"),
        Err(error) => serde_json::json!({ "error": error.message }).to_string(),
    }
}
