//! Frontend compilation pipeline, module resolution, and semantic session boundary for Hew.

/// Build identity shared by the compiler driver and its frontend consumers.
pub const VERSION: &str = env!("HEW_VERSION");

pub use hew_sir::COMPILER_STACK_SIZE;

mod checked_std;
pub mod command;
mod compile_time;
pub mod cost;
mod coverage;
mod diagnostics;
pub mod echo;
mod frontend_options;
mod host;
mod host_admission;
pub mod live;
mod manifest;
mod missing_module;
mod module_graph;
mod module_loader;
mod observation;
mod pipeline;
mod session;
mod shared_std;
mod source_paths;
mod source_set;
#[cfg(test)]
mod tests;

pub use checked_std::{CheckedStd, StdKey};
pub use cost::{
    CostAction, CostCategory, CostEvent, CostReport, CostSpan, PhysicalBoundarySend, PhysicalError,
};
pub use coverage::{SourceCoverageCounter, SourceCoverageMap};
pub use diagnostics::{
    hir_diagnostics_to_frontend, is_warning_diagnostic, line_map_from_source,
    ownership_diagnostics_to_frontend, paths_name_same_file, refusals_to_frontend,
    session_error_to_frontend, CheckOutput, DiagnosticCodeDoc, DiagnosticSource,
    FrontendDiagnostic, FrontendDiagnosticKind, FrontendFailure, FrontendMessageDiagnostic,
    FrontendMessageNote, SourceSnapshot, FRONTEND_DIAGNOSTIC_DOCS, SESSION_DIAGNOSTIC_DOCS,
};
pub use frontend_options::{declaration_name, FrontendOptions, HostAdmission};
pub use manifest::{
    compiler_is_past, compiler_supports, default_edition, earlier_series, validate_manifest_text,
    DepSpec, DepTable, COMPILER_VERSION, DEFAULT_EDITION, SUPPORTED_EDITIONS,
};
pub use module_graph::{attach_prelude_std_modules, build_module_graph, inject_implicit_imports};
pub use module_loader::{
    importable_modules, importable_segments, module_membership, resolve_module_import,
    ImportResolutionContext, ResolvedImport,
};
pub use observation::Observation;
pub use pipeline::{
    check_file, check_file_with_state, check_program, parse_source, run_document_frontend,
    run_file_frontend_to_expansion, run_file_frontend_to_typecheck, run_program_frontend,
    run_program_frontend_to_typecheck, run_source_frontend, test_module, typecheck_program,
    DocumentFrontendState, FileFrontendState, ProgramFrontendState, SourceAnalysisBatch,
    TypeCheckResult,
};
pub use session::{
    CheckSet, DiagnosticPolicy, Session, SessionError, SessionOutput, SessionTarget,
};
pub use source_paths::{
    display_source_path, register_source_path, source_path_policy, table_source_path,
    SourcePathPolicy, SourcePathScope,
};
pub use source_set::{source_fingerprint, SharedSources, SourceSet};

pub use diagnostics::{display_path, portable_path};
pub(crate) use module_loader::anchor_for;
pub(crate) use source_set::read_source;
