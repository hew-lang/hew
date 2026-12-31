//! Semantic compilation session boundary shared across execution targets.

use crate::frontend_options::FrontendOptions;
use crate::source_paths::{display_source_path, table_source_path};

/// Target facts that must stay coupled across type-checking, HIR lowering,
/// and code generation.
///
/// Three distinct inputs govern layout and width across the compiler, and this
/// type keeps them separate:
///
/// 1. **Host memory layout**: the architecture of the machine running the
///    compiler itself (`cfg!(target_pointer_width)`). Hew language semantics
///    never consult this.
/// 2. **Language pointer width** ([`Self::pointer_width`]): the width of Hew
///    `isize` and `usize` for type-checking, literal range validation, and HIR
///    constant folding. Derived solely from `hir_arch` (`Wasm32` -> 32-bit;
///    every other architecture, including the browser VM's pinned `X86_64`,
///    -> 64-bit).
/// 3. **Target ABI layout** (`codegen_triple`): the LLVM target triple from
///    which backend `TargetData` and physical layouts are chosen. `None` for
///    non-codegen hosts such as the browser sandbox VM ([`Self::browser`]),
///    which interprets verified semantics with no machine ABI at all.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SessionTarget {
    pub hir_arch: hew_hir::TargetArch,
    /// Interpreter admission is independent of the language pointer width.
    pub sandbox: bool,
    /// The program is a wasm side module, run by a host that supplies the
    /// runtime and may carry its HTTP messages.
    pub wasm_module_host: bool,
    /// Optional LLVM target triple from which backend `TargetData` is chosen.
    /// `None` for non-codegen hosts (such as [`Self::browser`]) and check-only
    /// sessions that never enter code generation.
    pub codegen_triple: Option<String>,
}

impl Default for SessionTarget {
    fn default() -> Self {
        Self::native()
    }
}

impl SessionTarget {
    #[must_use]
    pub fn native() -> Self {
        Self {
            hir_arch: hew_hir::TargetArch::host(),
            sandbox: false,
            wasm_module_host: false,
            codegen_triple: None,
        }
    }

    /// The browser sandbox VM.
    ///
    /// The VM interprets verified semantics with its own deterministic
    /// scheduler and has no machine layout at all, so this is not a codegen
    /// target and carries no triple. It is pinned to a 64-bit architecture
    /// because `isize` and `usize` are 64-bit in the VM, matching the native
    /// execution the parity oracle compares against, and pinned to one exact
    /// architecture so a browser result does not vary with the host that built
    /// the wasm package.
    #[must_use]
    pub fn browser() -> Self {
        Self {
            hir_arch: hew_hir::TargetArch::X86_64,
            sandbox: true,
            wasm_module_host: false,
            codegen_triple: None,
        }
    }

    /// Construct a codegen target with its HIR architecture and LLVM triple.
    #[must_use]
    pub fn for_codegen(hir_arch: hew_hir::TargetArch, codegen_triple: impl Into<String>) -> Self {
        Self {
            hir_arch,
            codegen_triple: Some(codegen_triple.into()),
            sandbox: false,
            wasm_module_host: false,
        }
    }

    /// A wasm side module, for a host that loads it beside the shared runtime.
    #[must_use]
    pub fn wasm_side_module(codegen_triple: impl Into<String>) -> Self {
        Self {
            wasm_module_host: true,
            ..Self::for_codegen(hew_hir::TargetArch::Wasm32, codegen_triple)
        }
    }

    /// The single authority mapping a session target to its language pointer
    /// width (`isize` and `usize`).
    ///
    /// `wasm32` codegen targets use 32-bit pointers; every other target,
    /// including the browser sandbox VM ([`Self::browser`], whose `hir_arch`
    /// is pinned to `X86_64`), uses 64-bit pointers.
    #[must_use]
    pub const fn pointer_width(&self) -> hew_types::PointerWidth {
        match self.hir_arch {
            hew_hir::TargetArch::Wasm32 => hew_types::PointerWidth::Bits32,
            hew_hir::TargetArch::X86_64
            | hew_hir::TargetArch::Aarch64
            | hew_hir::TargetArch::Other => hew_types::PointerWidth::Bits64,
        }
    }

    /// Whether wasm32 capability gates apply to this compilation target.
    ///
    /// Distinct from [`Self::pointer_width`]: the browser sandbox VM
    /// ([`Self::browser`]) runs inside a wasm32 host but executes 64-bit Hew
    /// semantics without wasm32 codegen gates.
    #[must_use]
    pub const fn is_wasm_target(&self) -> bool {
        matches!(self.hir_arch, hew_hir::TargetArch::Wasm32)
    }

    /// The LLVM target triple from which backend `TargetData` is chosen, if
    /// this session targets code generation.
    #[must_use]
    pub fn codegen_triple(&self) -> Option<&str> {
        self.codegen_triple.as_deref()
    }
}

/// What a session runs after the SIR is lowered and verified.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CheckSet {
    /// Verify, then run the SIR optimization passes and verify their result:
    /// the SIR a build, run or `hew query cow` report consumes.
    #[default]
    Build,
    /// Verify the lowered SIR only. Nothing in a diagnostics-only check reads
    /// the optimized form.
    Check,
}

/// Policy used when exposing diagnostics produced by a compilation session.
#[derive(Debug, Clone, Default)]
pub struct DiagnosticPolicy {
    pub warnings_as_errors: bool,
    pub lint_levels: hew_types::LintLevels,
}

/// The shared semantic compilation boundary. Every host enters through this
/// type with its target facts and resolved compilation roots explicit.
#[derive(Debug, Clone)]
pub struct Session {
    pub target: SessionTarget,
    pub checks: CheckSet,
    pub diagnostic_policy: DiagnosticPolicy,
}

impl Session {
    #[must_use]
    pub fn new(target: SessionTarget, diagnostic_policy: DiagnosticPolicy) -> Self {
        Self {
            target,
            checks: CheckSet::Build,
            diagnostic_policy,
        }
    }

    #[must_use]
    pub fn from_frontend_options(options: &FrontendOptions) -> Self {
        Self::new(
            options.target.clone(),
            DiagnosticPolicy {
                warnings_as_errors: options.warnings_as_errors,
                lint_levels: options.lint_levels.clone(),
            },
        )
    }

    /// Lower a checked source program through the shared semantic boundary.
    ///
    /// # Errors
    ///
    /// Returns HIR lowering or semantic verification diagnostics.
    pub fn lower_program(
        &self,
        program: &hew_parser::ast::Program,
        tco: &hew_types::TypeCheckOutput,
    ) -> Result<SessionOutput, SessionError> {
        self.lower_program_with_sources(program, tco, None)
    }

    /// Lower a checked program using the same std snapshot for debug positions.
    ///
    /// # Errors
    /// Returns HIR lowering or semantic verification diagnostics.
    pub fn lower_program_with_sources(
        &self,
        program: &hew_parser::ast::Program,
        tco: &hew_types::TypeCheckOutput,
        sources: Option<&crate::SourceSnapshot>,
    ) -> Result<SessionOutput, SessionError> {
        let module = self.lower_hir_program(program, tco)?;
        let mut roots = Self::source_roots(program, tco)?;
        roots.extend(tco.test_entry_plans.iter().map(|plan| plan.entry));
        self.lower_with_sources(hew_hir::analyze_hir(&module), tco, &roots, sources)
    }

    /// Lower checked declarations and generated test entries without entering SIR.
    ///
    /// # Errors
    /// Returns HIR lowering or test-entry installation diagnostics.
    pub fn lower_hir_program(
        &self,
        program: &hew_parser::ast::Program,
        tco: &hew_types::TypeCheckOutput,
    ) -> Result<hew_hir::HirModule, SessionError> {
        let _phase = hew_types::timing::Phase::start("HIR lowering");
        let mut lowered =
            hew_hir::lower_program(program, tco, &hew_hir::ResolutionCtx, self.target.hir_arch);
        if !lowered.diagnostics.is_empty() {
            return Err(SessionError::Hir(lowered.diagnostics));
        }
        if !tco.test_entry_plans.is_empty() {
            hew_hir::test_entry::install_test_entry_plans(
                &mut lowered.module,
                &tco.test_entry_plans,
            )
            .map_err(|message| SessionError::Lowering {
                callable: None,
                error: hew_sir::SirLoweringError::Internal(message),
                site: None,
            })?;
        }
        Ok(lowered.module)
    }

    /// Select concrete declarations exported by this checked source module.
    ///
    /// Root-source `pub` and `package` monomorphic functions require bodies.
    /// Imported declarations are not roots. Generic exports are templates:
    /// concrete caller demand supplies their specializations. These roots do
    /// not establish a public C calling convention or a stable embedding ABI.
    /// The checker-selected process entry is added by semantic lowering.
    ///
    /// # Errors
    ///
    /// Returns an error if a selected declaration lacks checker identity.
    pub fn source_roots(
        program: &hew_parser::ast::Program,
        tco: &hew_types::TypeCheckOutput,
    ) -> Result<Vec<hew_types::DefId>, SessionError> {
        let program = tco
            .normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);
        // A file import's public declarations remain imports, with their own
        // source identities, rather than authored root exports.
        let root_items = program
            .module_graph
            .as_ref()
            .and_then(|graph| graph.modules.get(&graph.root))
            .map_or(program.items.as_slice(), |root| root.items.as_slice());
        root_items
            .iter()
            .enumerate()
            .filter_map(|(ordinal, (item, span))| {
                let hew_parser::ast::Item::Function(function) = item else {
                    return None;
                };
                if !function.visibility.is_pub()
                    || function
                        .type_params
                        .as_ref()
                        .is_some_and(|params| !params.is_empty())
                {
                    return None;
                }
                let occurrence = hew_types::DeclarationOccurrence::new_with_synthetic_ordinal(
                    tco.defs.root_module(),
                    span,
                    ordinal,
                    hew_types::DeclarationKind::Function,
                    0,
                );
                Some(
                    tco.defs
                        .declaration(occurrence)
                        .ok_or_else(|| SessionError::Lowering {
                            callable: None,
                            error: hew_sir::SirLoweringError::Internal(format!(
                                "exported source declaration at {span:?} has no checked identity"
                            )),
                            site: Some(hew_sir::SourceSite {
                                span: span.clone(),
                                source: hew_sir::FunctionSourceOrigin::RootUnit,
                            }),
                        }),
                )
            })
            .collect()
    }

    /// Verify and canonicalize ownership semantics shared by every host.
    /// `roots` are resolved concrete declarations, in addition to the selected
    /// process entry. Source consumers use [`Self::source_roots`] to preserve
    /// the same export policy as [`Self::lower_program`].
    ///
    /// # Errors
    ///
    /// Returns the first failing semantic boundary with its diagnostics.
    pub fn lower_hir_module(
        &self,
        module: &hew_hir::HirModule,
        tco: &hew_types::TypeCheckOutput,
        roots: &[hew_types::DefId],
    ) -> Result<SessionOutput, SessionError> {
        let phase = hew_types::timing::Phase::start("HIR verification");
        let analysis = hew_hir::analyze_hir(module);
        drop(phase);
        self.lower_analyzed_hir(analysis, tco, roots)
    }

    /// Reuse structural and source facts for an unchanged HIR module.
    ///
    /// # Errors
    /// Returns HIR diagnostics or a failure of semantic lowering or verification.
    pub fn lower_analyzed_hir(
        &self,
        analysis: hew_hir::HirAnalysis<'_>,
        tco: &hew_types::TypeCheckOutput,
        roots: &[hew_types::DefId],
    ) -> Result<SessionOutput, SessionError> {
        self.lower_with_sources(analysis, tco, roots, None)
    }

    fn lower_with_sources(
        &self,
        analysis: hew_hir::HirAnalysis<'_>,
        tco: &hew_types::TypeCheckOutput,
        roots: &[hew_types::DefId],
        sources: Option<&crate::SourceSnapshot>,
    ) -> Result<SessionOutput, SessionError> {
        let module = analysis.module();
        if !analysis.diagnostics().is_empty() {
            return Err(SessionError::Hir(analysis.diagnostics().to_vec()));
        }
        let mut roots = roots.to_vec();
        roots.extend(tco.c_abi.exports.keys().copied());
        let phase = hew_types::timing::Phase::start("SIR lowering");
        let sir = hew_sir::lower_for_verification(analysis, tco, &roots).map_err(|errors| {
            let Some(error) = errors.into_iter().next() else {
                return SessionError::Lowering {
                    callable: None,
                    error: hew_sir::SirLoweringError::Internal(
                        "root selection failed without reporting a cause".into(),
                    ),
                    site: None,
                };
            };
            SessionError::Lowering {
                callable: None,
                error: error.reason.with_context(&format!(
                    "SIR root `{}`",
                    module.defs.path(error.declaration)
                )),
                site: None,
            }
        })?;
        require_complete_semantics(
            sir.lowered(),
            module.entry_exit_plan.is_some(),
            &module.defs,
        )?;
        drop(phase);
        let phase = hew_types::timing::Phase::start("SIR verification");
        let mut sir = sir
            .verify()
            .map_err(SessionError::from_semantic_diagnostics)?;
        drop(phase);
        let semantic = &sir.lowered().module;
        if semantic.test_entries.len() != module.test_entry_plans.len()
            || semantic
                .test_entries
                .iter()
                .zip(&module.test_entry_plans)
                .any(|(entry, plan)| entry.declaration != plan.entry)
        {
            return Err(SessionError::Lowering {
                callable: None,
                error: hew_sir::SirLoweringError::Internal(
                    "semantic test dispatcher does not match checked entry plans".into(),
                ),
                site: None,
            });
        }
        let body_index = semantic.function_index();
        let mut compiled_roots = roots
            .iter()
            .map(|declaration| {
                let callable = semantic
                    .callable_for_declaration(declaration)
                    .ok_or_else(|| SessionError::Lowering {
                        callable: None,
                        error: hew_sir::SirLoweringError::Internal(format!(
                            "selected declaration {declaration:?} has no semantic callable"
                        )),
                        site: None,
                    })?
                    .id;
                require_semantic_body(semantic, &body_index, callable)?;
                Ok(callable)
            })
            .collect::<Result<Vec<_>, SessionError>>()?;
        if let Some(entry) = semantic.entry_callable {
            compiled_roots.push(entry);
        }
        for entry in &semantic.test_entries {
            require_semantic_body(semantic, &body_index, entry.callable)?;
            compiled_roots.push(entry.callable);
        }
        compiled_roots.sort_unstable();
        compiled_roots.dedup();
        if self.checks == CheckSet::Build {
            let _phase = hew_types::timing::Phase::start("SIR optimization");
            sir = sir
                .optimize()
                .map_err(SessionError::from_semantic_diagnostics)?;
        }
        // Only a file-backed program has host debug files. A virtual file
        // index must never open a namesake in the process working directory.
        let sources = if tco.defs.uses_filesystem_sources() {
            source_files(&tco.file_span_indices, &sir.lowered().module, sources)
        } else {
            std::collections::BTreeMap::new()
        };
        Ok(SessionOutput {
            target: self.target.clone(),
            sir,
            compiled_roots,
            sources,
            file_span_indices: std::sync::Arc::clone(&tco.file_span_indices),
            sources_snapshot: None,
        })
    }
}

/// Measure every source file a lowered body indexes, by file span index. A
/// file that cannot be read (an in-memory root) is left out; its bodies keep
/// their sites but carry no lines.
fn source_files(
    indices: &hew_parser::module::FileSpanIndices,
    module: &hew_sir::SemModule,
    snapshot: Option<&crate::SourceSnapshot>,
) -> std::collections::BTreeMap<u32, hew_mir::physical::PhysicalSourceFile> {
    let files: std::collections::BTreeSet<u32> = module
        .functions
        .iter()
        .filter_map(|function| module.debug.item_file(function.id))
        .collect();
    files
        .into_iter()
        .filter_map(|file| {
            let path = indices.file_path(file)?;
            let display = table_source_path(path).to_string_lossy().into_owned();
            let canonical = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
            let debug_path = display_source_path(&canonical);
            // Cache the measured bytes only. Path remapping is a property
            // of the command and may differ between concurrent compilations.
            let mut source = if let Some(std) = snapshot.and_then(|s| s.documents.std_file(path)) {
                let mut source = std
                    .physical
                    .get_or_init(|| {
                        hew_mir::physical::PhysicalSourceFile::new(
                            canonical,
                            String::new(),
                            &std.source,
                        )
                    })
                    .clone();
                source.display = display;
                source
            } else {
                // The text this run compiled, not one saved since.
                let text = snapshot
                    .and_then(|snapshot| snapshot.documents.admitted_text(path))
                    .or_else(|| std::fs::read_to_string(path).ok().map(Into::into))?;
                hew_mir::physical::PhysicalSourceFile::new(canonical, display, &text)
            };
            source.debug_path = debug_path;
            Some((file, source))
        })
        .collect()
}

/// Verified semantic compilation result, independent of the execution host.
#[derive(Debug)]
pub struct SessionOutput {
    target: SessionTarget,
    pub(crate) sir: hew_sir::VerifiedModule,
    compiled_roots: Vec<hew_sir::CallableId>,
    /// Source files the lowered bodies index, for the image's file table.
    pub(crate) sources: std::collections::BTreeMap<u32, hew_mir::physical::PhysicalSourceFile>,
    file_span_indices: std::sync::Arc<hew_parser::module::FileSpanIndices>,
    sources_snapshot: Option<std::sync::Arc<crate::SourceSnapshot>>,
}

impl SessionOutput {
    /// Attach the admitted [`SourceSnapshot`] so [`Self::cost_report`] resolves
    /// positions from unsaved buffers rather than re-reading disk.
    #[must_use]
    pub fn with_sources(mut self, sources: std::sync::Arc<crate::SourceSnapshot>) -> Self {
        // The native file table uses the same authored root as the source
        // snapshot. Standalone examples retain the document's exact bytes.
        if let Some(file) = self.sources.get_mut(&0) {
            if let Some(origin) = sources.documents.standalone_origin(&file.path) {
                file.path = origin.to_path_buf();
                file.display = table_source_path(origin).to_string_lossy().into_owned();
                file.debug_path = display_source_path(origin);
            }
        }
        self.sources_snapshot = Some(sources);
        self
    }

    /// Target facts under which this semantic module was lowered.
    #[must_use]
    pub fn target(&self) -> &SessionTarget {
        &self.target
    }

    /// Resolved entry and export roots whose complete call closures were lowered.
    #[must_use]
    pub fn compiled_roots(&self) -> &[hew_sir::CallableId] {
        &self.compiled_roots
    }

    /// Inspect the verified semantic result without invalidating it.
    #[must_use]
    pub fn semantics(&self) -> &hew_sir::LoweredModule {
        self.sir.lowered()
    }

    /// Consume the session result and relinquish its verification guarantee.
    #[must_use]
    pub fn into_semantics(self) -> hew_sir::LoweredModule {
        self.sir.into_lowered()
    }

    /// Prepare one physical type inventory tied to this checked semantic input.
    #[must_use]
    pub fn physical_plan(&self) -> hew_mir::physical::PhysicalPlan<'_> {
        hew_mir::physical::PhysicalPlan::new(self.sir.checked()).with_sources(self.sources.clone())
    }

    /// Project verified per-line waits, copies, closes and boundary sends on
    /// demand from optimized SIR and [`PhysicalPlan`]'s target-independent
    /// recipe inventory without invoking LLVM or target layout lowering.
    ///
    /// # Errors
    /// Returns [`hew_mir::PhysicalError`] if a verified type lacks a required
    /// physical glue descriptor.
    pub fn cost_report(&self) -> Result<crate::cost::CostReport, hew_mir::PhysicalError> {
        self.project_cost_report(self.sources_snapshot.as_deref())
    }

    /// Project a per-line cost report using the provided admitted
    /// [`SourceSnapshot`] for source text and positions.
    ///
    /// # Errors
    /// Returns [`hew_mir::PhysicalError`] if a verified type lacks a required
    /// physical glue descriptor.
    pub fn cost_report_with_sources(
        &self,
        sources: &crate::SourceSnapshot,
    ) -> Result<crate::cost::CostReport, hew_mir::PhysicalError> {
        self.project_cost_report(Some(sources))
    }

    fn project_cost_report(
        &self,
        admitted_sources: Option<&crate::SourceSnapshot>,
    ) -> Result<crate::cost::CostReport, hew_mir::PhysicalError> {
        let physical = self.physical_plan().cost_report()?;
        Ok(crate::cost::build_cost_report(
            physical,
            &self.file_span_indices,
            admitted_sources,
            &self.sources,
        ))
    }

    /// Realize verified semantics using the backend's measured target layouts.
    ///
    /// # Errors
    ///
    /// Returns a physical lowering or verification diagnostic.
    pub fn lower_physical(
        &self,
        target: hew_mir::PhysicalTarget,
    ) -> Result<hew_mir::VerifiedPhysicalModule, hew_mir::PhysicalError> {
        self.physical_plan().lower(target)
    }
}

/// Diagnostics from the shared semantic compilation boundary.
#[derive(Debug)]
pub enum SessionError {
    Hir(Vec<hew_hir::HirDiagnostic>),
    Semantic(Vec<hew_sir::SirDiagnostic>),
    /// Source ownership obligations diagnosed by the semantic lifetime flow.
    Ownership(Vec<hew_sir::SirDiagnostic>),
    Selection(String),
    /// The `E_OWN_*` refusals of source constructs, one per refused
    /// callable, in source order with the root file first.
    Refusals(Vec<hew_sir::SirSourceRefusal>),
    Lowering {
        callable: Option<hew_sir::CallableId>,
        error: hew_sir::SirLoweringError,
        /// The provoking construct's span and the file it indexes, when SIR
        /// could attribute one. `None` for a session-level refusal
        /// with no declaration of its own (a missing entry, an unresolved
        /// root).
        site: Option<hew_sir::SourceSite>,
    },
}

impl SessionError {
    fn from_semantic_diagnostics(mut diagnostics: Vec<hew_sir::SirDiagnostic>) -> Self {
        // One source binding can reach several lowered bodies, such as the
        // handler and stream body of a `receive gen fn`; it is reported once.
        let mut reported = Vec::new();
        diagnostics.retain(|diagnostic| {
            let fresh = !reported.contains(&diagnostic.kind);
            if fresh {
                reported.push(diagnostic.kind.clone());
            }
            fresh
        });
        if diagnostics.iter().all(|diagnostic| {
            matches!(
                diagnostic.kind,
                hew_sir::SirDiagnosticKind::UnconsumedLinear { .. }
                    | hew_sir::SirDiagnosticKind::UnconsumedLinearField { .. }
                    | hew_sir::SirDiagnosticKind::AbandonMovesSelf { .. }
                    | hew_sir::SirDiagnosticKind::ReceiverAmbiguous { .. }
            )
        }) {
            Self::Ownership(diagnostics)
        } else {
            Self::Semantic(diagnostics)
        }
    }
}

impl std::fmt::Display for SessionError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Hir(diagnostics) => write!(formatter, "HIR verification failed: {diagnostics:?}"),
            Self::Ownership(diagnostics) => {
                write!(formatter, "unconsumed linear values: {diagnostics:?}")
            }
            Self::Semantic(diagnostics) => {
                write!(formatter, "SIR verification failed: {diagnostics:?}")
            }
            Self::Lowering { error, .. } => error.fmt(formatter),
            Self::Refusals(refusals) => {
                for (at, refusal) in refusals.iter().enumerate() {
                    if at > 0 {
                        formatter.write_str("; ")?;
                    }
                    write!(formatter, "{}: {}", refusal.kind.code(), refusal.message)?;
                }
                Ok(())
            }
            Self::Selection(message) => formatter.write_str(message),
        }
    }
}

impl std::error::Error for SessionError {}

/// Headers without bodies are valid SIR, but a selected executable must close
/// every demanded body. Join by resolved identity, never by emitted names: a
/// refusal names its callable's declaration as `defs` renders it.
fn require_complete_semantics(
    sir: &hew_sir::LoweredModule,
    entry_required: bool,
    defs: &hew_types::DefTable,
) -> Result<(), SessionError> {
    if entry_required && sir.module.entry_callable.is_none() {
        return Err(SessionError::Lowering {
            callable: None,
            error: hew_sir::SirLoweringError::Internal(
                "the selected process entry has no semantic callable".into(),
            ),
            site: None,
        });
    }
    // Bodies the program does not reach are refused as well; one reached
    // and swept alike is reported once.
    let mut refusals = sir.unreached_refusals.clone();
    refusals.extend(sir.lifetime_refusals.iter().cloned());
    for (callable, status) in &sir.callable_statuses {
        // Each refused callable reports its source step; a compiler failure
        // is reported alone, named by its declaration.
        if let Some(refusal) = hew_sir::SirSourceRefusal::of_status(status) {
            refusals.push(refusal);
            continue;
        }
        let hew_sir::SirLoweringStatus::Failed {
            reason,
            span,
            source,
        } = status
        else {
            continue;
        };
        let name = sir
            .module
            .callable(*callable)
            .map_or("<unknown>".into(), |item| {
                defs.callable_diagnostic_path(item.declaration)
            });
        let site = span
            .clone()
            .filter(|_| *source != hew_sir::FunctionSourceOrigin::Unknown)
            .map(|span| hew_sir::SourceSite {
                span,
                source: source.clone(),
            });
        return Err(SessionError::Lowering {
            callable: Some(*callable),
            error: reason
                .clone()
                .with_context(&format!("semantic lowering of `{name}`")),
            site,
        });
    }
    if !refusals.is_empty() {
        let at = |refusal: &hew_sir::SirSourceRefusal| {
            refusal.span.as_ref().map(|span| (span.start, span.end))
        };
        refusals.sort_by(|a, b| a.source.cmp(&b.source).then_with(|| at(a).cmp(&at(b))));
        refusals.dedup();
        return Err(SessionError::Refusals(refusals));
    }
    let body_index = sir.module.function_index();
    for callable in sir
        .module
        .structural_display
        .values()
        .filter_map(|render| render.display)
    {
        require_semantic_body(&sir.module, &body_index, callable)?;
    }
    for plan in sir.module.value_capabilities.values() {
        if let Some(callable) = plan.callable {
            require_semantic_body(&sir.module, &body_index, callable)?;
        }
    }
    if let Some(entry) = sir.module.entry_callable {
        require_semantic_body(&sir.module, &body_index, entry)?;
    }
    for function in &sir.module.functions {
        for block in &function.blocks {
            if let hew_sir::SemTerminator::Call { callee, .. } = &block.terminator {
                require_semantic_body(&sir.module, &body_index, *callee)?;
            }
        }
    }
    Ok(())
}

fn require_semantic_body(
    module: &hew_sir::SemModule,
    body_index: &hew_sir::SemFunctionIndex<'_>,
    callable: hew_sir::CallableId,
) -> Result<(), SessionError> {
    if body_index.function(callable).is_none() {
        let name = module
            .callable(callable)
            .map_or("<unknown>", |item| item.symbol.as_str());
        return Err(SessionError::Lowering {
            callable: Some(callable),
            error: hew_sir::SirLoweringError::Internal(format!(
                "required semantic callable `{name}` has no body"
            )),
            site: None,
        });
    }
    Ok(())
}

#[cfg(test)]
mod session_completion_tests {
    use super::*;
    use crate::pipeline::{parse_source, run_file_frontend_to_typecheck};

    #[test]
    fn deferred_suspension_counts_releases_in_each_demanded_instance() {
        let declarations = r"
            type Ticket { output: Option<Sink<i64>>; }
            fn release<T>(consume _value: T) {}
            fn cleanup<T>(consume value: T) { defer { release(value); } }
        ";
        for (main, refused) in [
            ("fn main() {}", false),
            ("fn main() { cleanup(1); }", false),
            (
                "fn main() { cleanup(1); cleanup(Ticket { output: .None }); }",
                true,
            ),
        ] {
            let source = format!("{declarations}{main}");
            let program = parse_source(&source, "defer-instance.hew").unwrap();
            let mut checker =
                hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
            let tco = checker.check_program(&program);
            assert!(tco.errors.is_empty(), "{:?}", tco.errors);
            let result = Session::new(SessionTarget::native(), DiagnosticPolicy::default())
                .lower_program(&program, &tco);
            if refused {
                let Err(SessionError::Refusals(refusals)) = result else {
                    panic!("SIR must refuse the suspending cleanup: {:?}", result.err());
                };
                let [refusal] = refusals.as_slice() else {
                    panic!("expected one refusal, got {refusals:?}");
                };
                assert_eq!(refusal.kind, hew_sir::SirOwnershipError::DeferredSuspend);
                assert_eq!(&source[refusal.span.clone().unwrap()], "release(value)");
                assert!(refusal.step.is_none());
            } else {
                assert!(result.is_ok(), "{:?}", result.err());
            }
        }
    }

    #[test]
    fn an_unused_defer_is_checked_for_suspension() {
        for (body, step) in [
            ("sleep(1ms);", Some("sleep(1ms)")),
            ("for item in ready() { println(item); }", None),
            (
                "for item in delayed() { println(item); }",
                Some("delayed()"),
            ),
            ("make().finish();", Some("make().finish()")),
            ("make();", Some("make()")),
            ("scope { let _child = fork { 1 }; };", Some("fork { 1 }")),
            (
                "scope within 1ms { println(1); };",
                Some("scope within 1ms { println(1); }"),
            ),
        ] {
            let source = format!(
                "gen fn ready() -> i64 {{ yield 1; }}
                 gen fn delayed() -> i64 {{ sleep(1ms); yield 1; }}
                 type Ticket {{ output: Option<Sink<i64>>; }}
                 impl Ticket {{ fn finish(consume self) {{ sleep(1ms); }} }}
                 fn make() -> Ticket {{ Ticket {{ output: .None }} }}
                 fn unused() {{ defer {{ {body} }} }}
                 fn main() {{}}"
            );
            let program = parse_source(&source, "unused-defer.hew").unwrap();
            let mut checker =
                hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
            let tco = checker.check_program(&program);
            assert!(tco.errors.is_empty(), "{:?}", tco.errors);
            let result = Session::new(SessionTarget::native(), DiagnosticPolicy::default())
                .lower_program(&program, &tco);
            let Some(step) = step else {
                assert!(result.is_ok(), "{body}: {:?}", result.err());
                continue;
            };
            let Err(SessionError::Refusals(refusals)) = result else {
                panic!(
                    "unused defer must be refused for {body}: {:?}",
                    result.err()
                );
            };
            let [refusal] = refusals.as_slice() else {
                panic!("expected one refusal, got {refusals:?}");
            };
            assert_eq!(refusal.kind, hew_sir::SirOwnershipError::DeferredSuspend);
            assert_eq!(&source[refusal.span.clone().unwrap()], step);
        }
    }

    fn complete_module() -> (hew_sir::LoweredModule, std::sync::Arc<hew_types::DefTable>) {
        let program = parse_source(
            "fn leaf() -> i64 { 7 } fn unused() -> i64 { 9 } fn main() -> i64 { leaf() }",
            "completion.hew",
        )
        .unwrap();
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
        let tco = checker.check_program(&program);
        assert!(tco.errors.is_empty(), "{:?}", tco.errors);
        let sir = Session::new(SessionTarget::native(), DiagnosticPolicy::default())
            .lower_program(&program, &tco)
            .unwrap()
            .into_semantics();
        (sir, std::sync::Arc::clone(&tco.defs))
    }

    /// `unused` is declared and never called. Demand reaches neither its
    /// header nor its body, and that absence is not an incomplete lowering:
    /// the gate asks for the entry, the callees the bodies name and the
    /// selected capability plans, not for every declaration in the source.
    #[test]
    fn a_declaration_the_entry_never_reaches_does_not_make_a_module_incomplete() {
        let (sir, defs) = complete_module();
        assert!(
            sir.module
                .callables
                .iter()
                .all(|callable| !callable.symbol.contains("unused")),
            "an uncalled declaration must not be admitted a callable: {:?}",
            sir.module.callables
        );
        require_complete_semantics(&sir, true, &defs).unwrap();
    }

    #[test]
    fn selected_entry_must_have_a_callable_and_body() {
        let (mut sir, defs) = complete_module();
        let entry = sir.module.entry_callable.unwrap();
        sir.module
            .functions
            .retain(|function| function.callable != entry);
        assert!(matches!(
            require_complete_semantics(&sir, true, &defs),
            Err(SessionError::Lowering { callable: Some(id), error: hew_sir::SirLoweringError::Internal(_), .. }) if id == entry
        ));
        sir.module.entry_callable = None;
        assert!(matches!(
            require_complete_semantics(&sir, true, &defs),
            Err(SessionError::Lowering {
                callable: None,
                error: hew_sir::SirLoweringError::Internal(_),
                ..
            })
        ));
    }

    #[test]
    fn demanded_callee_must_have_a_body() {
        let (mut sir, defs) = complete_module();
        let callee = sir
            .module
            .functions
            .iter()
            .flat_map(|function| &function.blocks)
            .find_map(|block| match block.terminator {
                hew_sir::SemTerminator::Call { callee, .. } => Some(callee),
                _ => None,
            })
            .expect("the source contains a direct call");
        sir.module
            .functions
            .retain(|function| function.callable != callee);
        assert!(matches!(
            require_complete_semantics(&sir, true, &defs),
            Err(SessionError::Lowering { callable: Some(id), error: hew_sir::SirLoweringError::Internal(_), .. }) if id == callee
        ));
    }

    #[test]
    fn lowering_refusal_cannot_be_hidden_by_a_verified_body() {
        let (mut sir, defs) = complete_module();
        let entry = sir.module.entry_callable.unwrap();
        let (_, status) = sir
            .callable_statuses
            .iter_mut()
            .find(|(callable, _)| *callable == entry)
            .unwrap();
        *status = hew_sir::SirLoweringStatus::Failed {
            reason: hew_sir::SirLoweringError::Ownership {
                kind: hew_sir::SirOwnershipError::ConsumeBorrowed,
                message: "deliberate ownership refusal".into(),
                span: None,
                detail: None,
            },
            span: None,
            source: hew_sir::FunctionSourceOrigin::Unknown,
        };
        let Err(SessionError::Refusals(refusals)) = require_complete_semantics(&sir, true, &defs)
        else {
            panic!("the refusal is reported");
        };
        assert_eq!(
            refusals,
            [hew_sir::SirSourceRefusal {
                help: Vec::new(),
                kind: hew_sir::SirOwnershipError::ConsumeBorrowed,
                message: "deliberate ownership refusal".into(),
                span: None,
                step: None,
                source: hew_sir::FunctionSourceOrigin::Unknown,
            }]
        );
    }

    #[test]
    fn source_exports_select_only_concrete_root_declarations() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("library.hew"),
            "pub fn imported() -> i64 { 99 }",
        )
        .unwrap();
        let source = dir.path().join("exports.hew");
        std::fs::write(&source,
            "import library; pub fn answer() -> i64 { helper() } package fn neighbour() -> i64 { 8 } fn helper() -> i64 { 42 } pub fn generic<T>(value: T) -> T { value }").unwrap();
        let state =
            run_file_frontend_to_typecheck(source.to_str().unwrap(), &FrontendOptions::default())
                .unwrap();
        let tco = state.typecheck_result.tco.as_ref().unwrap();
        let output = Session::new(SessionTarget::native(), DiagnosticPolicy::default())
            .lower_program(&state.program, tco)
            .unwrap();
        let module = &output.semantics().module;
        assert!(module.entry_callable.is_none());
        assert_eq!(output.compiled_roots().len(), 2);
        // `SemFunction::name` carries the emitted symbol (`__hew_fn_answer`);
        // the declaration is the source-name authority, and selection is about
        // which declarations compile.
        let mut bodies = module
            .callables
            .iter()
            .filter(|callable| callable.source_origin == hew_sir::FunctionSourceOrigin::RootUnit)
            .map(|callable| module.defs.path(callable.declaration))
            .collect::<Vec<_>>();
        bodies.sort_unstable();
        assert_eq!(
            bodies,
            ["exports.answer", "exports.helper", "exports.neighbour"]
        );
        for root in output.compiled_roots() {
            assert!(module.function_index().function(*root).is_some());
        }
    }

    #[test]
    fn browser_and_wasm32_targets_preserve_distinct_pointer_widths_and_triples() {
        let browser = SessionTarget::browser();
        assert_eq!(browser.hir_arch, hew_hir::TargetArch::X86_64);
        assert_eq!(browser.pointer_width(), hew_types::PointerWidth::Bits64);
        assert_eq!(browser.pointer_width().bits(), 64);
        assert_eq!(browser.pointer_width().bytes(), 8);
        assert!(!browser.is_wasm_target());
        assert_eq!(browser.codegen_triple(), None);

        let wasm32 = SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, "wasm32-wasip1");
        assert_eq!(wasm32.hir_arch, hew_hir::TargetArch::Wasm32);
        assert_eq!(wasm32.pointer_width(), hew_types::PointerWidth::Bits32);
        assert_eq!(wasm32.pointer_width().bits(), 32);
        assert_eq!(wasm32.pointer_width().bytes(), 4);
        assert!(wasm32.is_wasm_target());
        assert_eq!(wasm32.codegen_triple(), Some("wasm32-wasip1"));
    }

    #[test]
    fn session_from_frontend_options_keeps_the_configured_target() {
        let options = FrontendOptions {
            target: SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, "wasm32-wasip1"),
            ..Default::default()
        };
        assert_eq!(
            Session::from_frontend_options(&options).target,
            options.target
        );
    }

    #[test]
    fn frontend_usize_literal_range_follows_session_target_width() {
        let over_u32_source = "const BIG: usize = 4294967296;\nfn main() -> usize { BIG }\n";

        let browser_options = FrontendOptions {
            target: SessionTarget::browser(),
            ..Default::default()
        };
        let browser_state =
            crate::run_source_frontend(over_u32_source, "browser_width.hew", &browser_options);
        assert!(
            browser_state.stopped.is_none(),
            "browser target (64-bit) must accept 4294967296 as usize: {:?}",
            browser_state.diagnostics
        );
        let browser_tco = browser_state
            .typecheck_result
            .as_ref()
            .and_then(|res| res.tco.as_ref())
            .expect("browser typecheck output");
        assert_eq!(browser_tco.pointer_width, hew_types::PointerWidth::Bits64);
        let browser_hir = Session::from_frontend_options(&browser_options)
            .lower_hir_program(&browser_state.program, browser_tco);
        assert!(
            browser_hir.is_ok(),
            "browser HIR lowering must fold 64-bit usize const cleanly: {browser_hir:?}"
        );

        let wasm32_options = FrontendOptions {
            target: SessionTarget::for_codegen(hew_hir::TargetArch::Wasm32, "wasm32-wasip1"),
            ..Default::default()
        };
        let wasm32_state =
            crate::run_source_frontend(over_u32_source, "wasm32_width.hew", &wasm32_options);
        assert!(
            wasm32_state.stopped.is_some(),
            "wasm32 target (32-bit) must reject 4294967296 as usize"
        );
        let wasm32_tco = wasm32_state
            .typecheck_result
            .as_ref()
            .and_then(|res| res.tco.as_ref())
            .expect("wasm32 typecheck output");
        assert_eq!(wasm32_tco.pointer_width, hew_types::PointerWidth::Bits32);

        let max_u32_source = "const MAX32: usize = 4294967295;\nfn main() -> usize { MAX32 }\n";
        let wasm32_ok =
            crate::run_source_frontend(max_u32_source, "wasm32_max.hew", &wasm32_options);
        assert!(
            wasm32_ok.stopped.is_none(),
            "wasm32 target (32-bit) must accept 4294967295 as usize: {:?}",
            wasm32_ok.diagnostics
        );
        let wasm32_ok_tco = wasm32_ok
            .typecheck_result
            .as_ref()
            .and_then(|res| res.tco.as_ref())
            .expect("wasm32 max typecheck output");
        assert_eq!(wasm32_ok_tco.pointer_width, hew_types::PointerWidth::Bits32);
        let wasm32_hir = Session::from_frontend_options(&wasm32_options)
            .lower_hir_program(&wasm32_ok.program, wasm32_ok_tco);
        assert!(
            wasm32_hir.is_ok(),
            "wasm32 HIR lowering must fold 32-bit usize const cleanly: {wasm32_hir:?}"
        );
    }
}
