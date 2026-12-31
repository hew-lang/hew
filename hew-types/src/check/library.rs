//! The implicit imports form the common dependency of every checked module.
//! Check them in a graph with no client and publish only immutable revisions.
use rustc_hash::FxHashSet as HashSet;
use std::collections::{BTreeMap, VecDeque};
use std::path::PathBuf;
use std::sync::{Arc, Mutex, OnceLock};

use hew_parser::ast::Program;
use hew_parser::module::{Module, ModuleGraph, ModulePath};

use super::{machine_normalize::NormalizedProgram, Checker};
use crate::module_registry::ModuleRegistry;
use crate::stdlib_authority::{IMPLICIT_PRELUDE_MODULE_LOADS, IMPLICIT_PRELUDE_STD_SOURCES};

/// A revision owns the downstream product. The checker cannot depend on
/// the HIR crate, which supplies the concrete type on first lowering.
#[derive(Debug, Default)]
pub struct LoweringSlot {
    items: OnceLock<Box<dyn std::any::Any + Send + Sync>>,
    single_use: bool,
}

impl LoweringSlot {
    /// Reserve the same identities even when no later request can reuse HIR.
    #[must_use]
    pub fn retained(&self) -> bool {
        !self.single_use
    }

    /// # Panics
    /// Panics if two different downstream stages claim the HIR slot.
    pub fn get<T: Default + Send + Sync + 'static>(&self) -> &T {
        self.items
            .get_or_init(|| Box::<T>::default())
            .downcast_ref()
            .expect("one HIR table type")
    }
}

type Sources = BTreeMap<PathBuf, Arc<str>>;

/// Retained by the frontend's selected library. A request holds its own
/// reference while a later editor revision replaces the published one.
#[derive(Default, Debug)]
pub struct Library {
    store: Mutex<Store>,
    single_use: bool,
}

#[derive(Debug, Default)]
struct Store {
    implicit: Option<Arc<Preparation>>,
    // The callable flow graph, outstanding obligations and solver progress
    // carry joint indices. Keep a small working set of resume points. The
    // module rows and bodies outlive eviction of a resume point.
    recent: VecDeque<Arc<Preparation>>,
    modules: BTreeMap<ModulePath, Arc<ModuleUnit>>,
}

#[derive(Debug)]
struct Preparation {
    order: Vec<ModulePath>,
    sources: Sources,
    ready: OnceLock<Arc<Unit>>,
}

/// Only the module and the sources reachable from it decide the lifetime
/// of its functions. Siblings imported by a client do not enter this key.
#[derive(Debug, Default)]
struct ModuleUnit {
    sources: Sources,
    lowering: Arc<LoweringSlot>,
    declarations: Mutex<Published>,
    bodies: Mutex<BTreeMap<crate::DefId, Arc<OnceLock<Body>>>>,
}

/// Handoff rows owned by one module, independent of its importers.
#[derive(Debug, Default)]
struct Published {
    signatures: super::HashMap<crate::DefId, Arc<super::FnSig>>,
    definitions: super::HashMap<crate::NominalId, Arc<super::TypeDef>>,
    expressions: super::HashMap<super::SpanKey, Arc<crate::ResolvedTy>>,
    annotations: super::HashMap<super::SpanKey, Arc<crate::ResolvedTy>>,
    bindings: super::HashMap<crate::env::TypeBindingId, Arc<crate::ResolvedTy>>,
    targets: super::HashMap<crate::DefId, Arc<super::CallTarget>>,
    dispatch: HashSet<Arc<Vec<(super::dispatch_table::MethodOwner, crate::DefId)>>>,
}

impl ModuleUnit {
    fn rows(&self) -> std::sync::MutexGuard<'_, Published> {
        self.declarations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }
}

type Owners<'a> = super::HashMap<crate::ModuleId, &'a ModuleUnit>;

fn span_owner(file: u32) -> Option<crate::ModuleId> {
    file.checked_sub(1)
        .map(|i| crate::ModuleId::library_slot(i as usize))
}

/// The base contains the implicit rows. Additional modules own only their
/// additions, including a separate set of rows per source in a directory.
macro_rules! publish {
    ($owners:expr, $facts:ident, $field:ident, $owner:expr) => {
        $facts.$field.freeze_with(|key, row| {
            let Some(unit) = ($owner)(key).and_then(|owner| $owners.get(&owner)) else {
                return Arc::new(row);
            };
            let mut rows = unit.rows();
            Arc::clone(
                rows.$field
                    .entry(key.clone())
                    .or_insert_with(|| Arc::new(row)),
            )
        });
    };
}

#[derive(Debug)]
pub(super) struct Unit {
    modules: BTreeMap<ModulePath, Arc<ModuleUnit>>,
    writers: Mutex<Vec<Checker>>,
    state: Checker,
    normalized: Option<Arc<NormalizedProgram>>,
}

#[derive(Clone, Debug)]
pub(super) struct Request {
    library: Arc<Library>,
    sources: Sources,
}

fn visit(graph: &ModuleGraph, id: &ModulePath, selected: &mut ModuleGraph) {
    if selected.modules.contains_key(id) {
        return;
    }
    let Some(module) = graph.modules.get(id) else {
        return;
    };
    selected.modules.insert(id.clone(), module.clone());
    for import in &module.imports {
        visit(graph, &import.target, selected);
    }
    if let Some(sources) = graph.item_sources.get(&id.dotted()) {
        selected.item_sources.insert(id.dotted(), sources.clone());
    }
    selected.topo_order.push(id.clone());
}

fn implicit_graph(graph: &ModuleGraph) -> ModuleGraph {
    let mut selected = ModuleGraph::new(ModulePath::root());
    for leaf in IMPLICIT_PRELUDE_MODULE_LOADS
        .into_iter()
        .chain(IMPLICIT_PRELUDE_STD_SOURCES.map(|(leaf, _)| leaf))
    {
        visit(graph, &ModulePath::new(["std", leaf]), &mut selected);
    }
    selected
}

impl Checker {
    /// Supply only the standard-library files admitted by the loader.
    pub fn set_library(&mut self, library: Arc<Library>, sources: BTreeMap<PathBuf, Arc<str>>) {
        self.library_request = Some(Request { library, sources });
    }

    pub(super) fn start_library(&mut self, program: &Program) -> Option<Arc<NormalizedProgram>> {
        let request = self.library_request.take()?;
        let graph = program.module_graph.as_ref()?;
        let mut selected = implicit_graph(graph);
        let mut extra: Vec<_> = graph
            .modules
            .iter()
            .filter_map(|(id, module)| {
                (id != &graph.root
                    && !selected.modules.contains_key(id)
                    && !module.source_paths.is_empty()
                    && module
                        .source_paths
                        .iter()
                        .all(|p| request.sources.contains_key(p)))
                .then_some(id)
            })
            .collect();
        // Keep the prefix identical for single-use and retained libraries.
        // Its declaration order is observable in compiler dumps.
        let base = if extra.is_empty() {
            None
        } else {
            Some(
                request
                    .library
                    .admit(self, &selected, &request.sources, None)?,
            )
        };
        extra.sort_unstable();
        for id in extra {
            visit(graph, id, &mut selected);
        }
        let unit = request
            .library
            .admit(self, &selected, &request.sources, base.as_ref())?;
        let mut state = unit.state.clone();
        state.library_unit = Some(Arc::clone(&unit));
        let _ = state.env.use_binding_range((1 << 31)..u32::MAX);
        state.has_checked_program = true;
        state.input_provider = self.input_provider.take();
        if let Some(provider) = &state.input_provider {
            state.module_registry.attach_inputs(Arc::clone(provider));
        }
        state.library_declarations = std::mem::take(&mut self.library_declarations);
        state.shipped_std_files = std::mem::take(&mut self.shipped_std_files);
        state.lint_levels = self.lint_levels.clone();
        state.lint_sources = std::mem::take(&mut self.lint_sources);
        state.entry_selection = self.entry_selection.take();
        state.test_entry_selections = self.test_entry_selections.take();
        state.test_entry_module = self.test_entry_module.take();
        state.repl_fragment = self.repl_fragment;
        state.actor_callbacks.inferred_inputs =
            std::mem::take(&mut self.actor_callbacks.inferred_inputs);
        state.impls_registered = false;
        state.seed_defs = Some(std::mem::take(&mut state.defs));
        *self = state;
        unit.normalized.clone()
    }

    fn prepare_library(
        &self,
        mut graph: ModuleGraph,
        sources: &Sources,
        base: Option<&Arc<Unit>>,
        units: BTreeMap<ModulePath, Arc<ModuleUnit>>,
        retain: bool,
    ) -> Unit {
        let _variables = crate::ty::TypeVarScope::enter();
        let mut state = if let Some(base) = base {
            let mut state = base.state.clone();
            state.library_unit = Some(Arc::clone(base));
            state.impls_registered = false;
            state.seed_defs = Some(std::mem::take(&mut state.defs));
            state
        } else {
            Self::new(ModuleRegistry::new(
                self.module_registry.std_roots().to_vec(),
            ))
        };
        state.wasm_target = self.wasm_target;
        state.wasm_module_host = self.wasm_module_host;
        state.sandbox_target = self.sandbox_target;
        state.pointer_width = self.pointer_width;
        state.embedded_prelude = Arc::clone(&self.embedded_prelude);
        state
            .prelude_declarations
            .clone_from(&self.prelude_declarations);
        state
            .library_declarations
            .clone_from(&self.library_declarations);
        let files = state.library_files();
        let selected_files: HashSet<_> = sources
            .keys()
            .filter_map(|path| files.slot(path).map(crate::ModuleId::library_slot))
            .collect();
        state
            .library_declarations
            .retain(|file, _| selected_files.contains(file));
        state.shipped_std_files = self
            .shipped_std_files
            .iter()
            .filter(|path| sources.contains_key(*path))
            .cloned()
            .collect();
        if let Some(provider) = &self.input_provider {
            state.set_input_provider(Arc::clone(provider));
        }
        state.lint_sources = self.lint_sources.clone();
        let modules: HashSet<_> = graph.modules.keys().cloned().collect();
        let _ = state.env.use_binding_range(0..(1 << 16));
        let root = graph.root.clone();
        graph.modules.insert(
            root.clone(),
            Module {
                id: root.clone(),
                items: Arc::default(),
                imports: Vec::new(),
                source_paths: Vec::new(),
                doc: None,
            },
        );
        graph.topo_order.push(root);
        let program = Program {
            items: vec![],
            module_doc: None,
            module_graph: Some(graph),
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        };
        let normalized =
            state.check_program_bodies(&program, true, base.and_then(|b| b.normalized.clone()));
        state.library_unit = None;
        state.close_library_inference(Some(&program));
        state.freeze_declarations();
        let mut owners = super::HashMap::default();
        for module in &modules {
            if let Some(entry) = program
                .module_graph
                .as_ref()
                .and_then(|g| g.modules.get(module))
            {
                let slot = &units[module].lowering;
                for path in &entry.source_paths {
                    if let Some(owner) = state.defs.module_for_source(path) {
                        state.library_lowering.insert(owner, Arc::clone(slot));
                        if !state.checked_library.contains(module) {
                            owners.insert(owner, &*units[module]);
                        }
                    }
                }
            }
        }
        if retain {
            state.freeze_dispatch(&owners);
            state.freeze_facts(&program, normalized.clone(), &owners);
        } else {
            state.dispatch.freeze(Arc::new);
            state.fn_sigs.freeze();
        }
        state.checked_library = modules;
        Unit {
            writers: Mutex::default(),
            modules: units,
            state,
            normalized,
        }
    }

    fn freeze_declarations(&mut self) {
        self.defs.freeze();
        self.scopes.freeze();
        self.trait_defs.freeze();
        self.trait_super.freeze();
        self.impl_method_declaration_ids.freeze();
        self.fn_def_spans.freeze();
        self.fn_visibility.freeze();
        self.type_visibility.freeze();
        self.type_namespace_owners.freeze();
        self.impl_bounds.freeze();

        self.impl_method_binders.freeze();
        self.source_impl_declarations.freeze();
        self.primitive_trait_impls.freeze();
        self.trait_impl_method_names.freeze();

        self.input_provider = None;
        self.module_registry.detach_inputs();
        self.lint_sources = super::LintSources::default();
        self.library_declarations.clear();
    }

    fn freeze_dispatch(&mut self, owners: &Owners<'_>) {
        self.dispatch.freeze(|entries| {
            let mut providers = entries.iter().map(|(_, id)| id.library_owner());
            let Some(Some(provider)) = providers.next() else {
                return Arc::new(entries);
            };
            let Some(unit) = owners
                .get(&provider)
                .filter(|_| providers.all(|file| file == Some(provider)))
            else {
                // A bucket spanning multiple providers belongs to this view.
                return Arc::new(entries);
            };
            let mut rows = unit.rows();
            if let Some(existing) = rows.dispatch.get(&entries) {
                return Arc::clone(existing);
            }
            let shared = Arc::new(entries);
            rows.dispatch.insert(Arc::clone(&shared));
            shared
        });
    }

    fn freeze_facts(
        &mut self,
        program: &Program,
        normalized: Option<Arc<NormalizedProgram>>,
        owners: &Owners<'_>,
    ) {
        self.ensure_handle_bearing_fresh();
        let mut recorder = self.clone();
        let mut additions = Box::<super::library_facts::LibraryFacts>::default();
        // Start from this graph's declarations, never from a sibling's list
        // of exports. A generated declaration may be absent in this view.
        additions
            .signatures
            .attach(self.fn_sigs.local().keys().filter_map(|id| {
                let unit = owners.get(&id.library_owner()?)?;
                let row = Arc::clone(unit.rows().signatures.get(id)?);
                Some((*id, row))
            }));
        additions
            .targets
            .attach(self.fn_sigs.local().keys().filter_map(|id| {
                let unit = owners.get(&id.library_owner()?)?;
                let row = Arc::clone(unit.rows().targets.get(id)?);
                Some((*id, row))
            }));
        additions
            .definitions
            .attach(self.type_defs.local().keys().filter_map(|id| {
                let unit = owners.get(&id.declaration().library_owner()?)?;
                let row = Arc::clone(unit.rows().definitions.get(id)?);
                Some((*id, row))
            }));
        recorder.finalization_memo.additions = Some(additions);
        let output = recorder.finish_program(program, normalized);
        if output.errors.is_empty() {
            self.registry.associated_types = recorder.registry.associated_types;
            self.expr_types = output.expr_types;
            self.annotation_types.clear();
            self.binding_types.clear();
            if let Some(mut facts) = recorder.finalization_memo.additions {
                facts.signatures = output.fn_sigs;
                facts.definitions = output.type_defs;
                facts.expressions = output.resolved_expr_types;
                facts.annotations = output.resolved_annotation_types;
                facts.bindings = output.resolved_binding_types;
                facts.targets = output.source_function_targets;
                publish!(owners, facts, signatures, |id: &crate::DefId| id
                    .library_owner());
                publish!(owners, facts, definitions, |id: &crate::NominalId| id
                    .declaration()
                    .library_owner());
                publish!(owners, facts, targets, |id: &crate::DefId| id
                    .library_owner());
                publish!(owners, facts, expressions, |key: &super::SpanKey| {
                    span_owner(key.module_idx)
                });
                publish!(owners, facts, annotations, |key: &super::SpanKey| {
                    span_owner(key.module_idx)
                });
                publish!(owners, facts, bindings, |id: &crate::env::TypeBindingId| {
                    span_owner(id.0 >> 16)
                });
                self.finalization_memo.base = Some(Arc::from(facts));
            }
            self.type_defs.freeze();
            self.fn_sigs.freeze();
        }
    }
}

impl Library {
    /// Discard the resume point after this request. The same library passes
    /// run, but only the final client needs a checked-output handoff.
    #[must_use]
    pub fn single_use() -> Self {
        Self {
            single_use: true,
            ..Self::default()
        }
    }

    fn admit(
        &self,
        checker: &Checker,
        selected: &ModuleGraph,
        available: &Sources,
        base: Option<&Arc<Unit>>,
    ) -> Option<Arc<Unit>> {
        let sources = source_set(selected, available)?;
        if self.single_use {
            // No later client can look up these modules. Keep their identity
            // slots and body cells without computing transitive source keys.
            let units = selected
                .topo_order
                .iter()
                .map(|id| {
                    let unit = base
                        .and_then(|b| b.modules.get(id))
                        .cloned()
                        .unwrap_or_else(|| {
                            Arc::new(ModuleUnit {
                                lowering: Arc::new(LoweringSlot {
                                    single_use: true,
                                    ..LoweringSlot::default()
                                }),
                                ..ModuleUnit::default()
                            })
                        });
                    (id.clone(), unit)
                })
                .collect();
            return Some(Arc::new(checker.prepare_library(
                selected.clone(),
                &sources,
                base,
                units,
                false,
            )));
        }
        let slot = {
            let mut store = self
                .store
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let matches = |slot: &Arc<Preparation>| {
                slot.order == selected.topo_order && slot.sources == sources
            };
            let fresh = || {
                Arc::new(Preparation {
                    order: selected.topo_order.clone(),
                    sources: sources.clone(),
                    ready: OnceLock::new(),
                })
            };
            if base.is_none() {
                if !store.implicit.as_ref().is_some_and(matches) {
                    store.implicit = Some(fresh());
                }
                Arc::clone(store.implicit.as_ref()?)
            } else {
                // A suspended solver indexes callback environments, effect
                // edges and pending obligations by offsets in the combined
                // graph. An offset from one module alone would identify a
                // different row after composition. Bound these checkpoints
                // independently of the module-owned rows and checked bodies.
                const RESUME_POINTS: usize = 6;
                let entry = store
                    .recent
                    .iter()
                    .position(matches)
                    .and_then(|index| store.recent.remove(index))
                    .unwrap_or_else(fresh);
                store.recent.push_front(Arc::clone(&entry));
                let evicted = (store.recent.len() > RESUME_POINTS).then(|| store.recent.pop_back());
                drop(store);
                drop(evicted);
                entry
            }
        };
        if let Some(unit) = slot.ready.get() {
            return Some(Arc::clone(unit));
        }
        let mut units = BTreeMap::new();
        for id in &selected.topo_order {
            if let Some(existing) = base.and_then(|b| b.modules.get(id)) {
                units.insert(id.clone(), Arc::clone(existing));
                continue;
            }
            let mut imports = implicit_graph(selected);
            visit(selected, id, &mut imports);
            let inputs = source_set(&imports, available)?;
            let mut store = self
                .store
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let entry = store.modules.entry(id.clone()).or_default();
            if entry.sources != inputs {
                *entry = Arc::new(ModuleUnit {
                    sources: inputs,
                    ..Default::default()
                });
            }
            units.insert(id.clone(), Arc::clone(entry));
        }
        Some(Arc::clone(slot.ready.get_or_init(|| {
            Arc::new(checker.prepare_library(selected.clone(), &sources, base, units, true))
        })))
    }
}

fn source_set(graph: &ModuleGraph, available: &Sources) -> Option<Sources> {
    graph
        .modules
        .values()
        .flat_map(|m| &m.source_paths)
        .map(|path| Some((path.clone(), Arc::clone(available.get(path)?))))
        .collect()
}

/// Calls discovered in a body go onto the next work list, so recursion
/// never waits on the same lock.
struct Body(Box<dyn Fn(&mut Checker) + Send + Sync>);

impl std::fmt::Debug for Body {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Body")
    }
}

impl Unit {
    fn writer(&self) -> Checker {
        let mut writer = self.state.clone();
        // The client already has the rows produced by the mandatory bodies.
        drop(writer.take_body());
        writer
    }

    pub(super) fn add_bodies(
        &self,
        client: &mut Checker,
        module: &Module,
        requests: &super::body_demand::Requests,
    ) {
        let module_rows = &self.modules[&module.id].bodies;
        for (&item, ids) in requests {
            let mut ordered: Vec<_> = ids.iter().copied().collect();
            ordered.sort_unstable();
            for id in ordered {
                let cell = Arc::clone(
                    module_rows
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .entry(id)
                        .or_default(),
                );
                let body = cell.get_or_init(|| {
                    let _variables = crate::ty::TypeVarScope::enter();
                    let spare = self
                        .writers
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .pop();
                    let mut state = spare.unwrap_or_else(|| self.writer());
                    let range = state
                        .defs
                        .library_body_range(id)
                        .expect("a library function has a reserved range");
                    state.next_default_span = (1_usize << 31) + range.start as usize;
                    // The upper quarter of library binding numbers belongs
                    // to bodies demanded independently of module registration.
                    let start = (1 << 30) + range.start / 2;
                    let end = (1 << 30) + range.end / 2;
                    let _ = state.env.use_binding_range(start..end);
                    let indices = Arc::clone(&state.file_span_indices);
                    let request = BTreeMap::from([(item, HashSet::from_iter([id]))]);
                    let declared = state.defs.len();
                    state.check_dependency_module_bodies(
                        &module.id,
                        module,
                        &indices,
                        Some(&request),
                    );
                    state.current_module = None;
                    state.current_module_idx = 0;
                    state.settle_literal_constraints();
                    state.close_library_inference(None);
                    assert!(
                        state.next_default_span <= (1_usize << 31) + range.end as usize,
                        "library default argument span range exhausted"
                    );
                    assert_eq!(
                        state.defs.len(),
                        declared,
                        "a shared library body added a declaration"
                    );
                    let body = state.take_body();
                    let mut writers = self
                        .writers
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    if writers.is_empty() {
                        writers.push(state);
                    }
                    body
                });
                (body.0)(client);
            }
        }
    }
}

// Follow every child, including generator producer substitutions and
// generic callable bounds. Open literals have an inference identity too.
fn has_variable(ty: &crate::Ty) -> bool {
    matches!(ty, crate::Ty::Var(_)) || ty.is_numeric_literal() || ty.any_child(&has_variable)
}

impl Checker {
    fn settle_library_constraints(&mut self, program: Option<&Program>) {
        self.resolve_inferred_call_returns();
        self.finish_literal_conversions();
        self.finish_variadic_arguments();
        self.report_literal_misfits();
        self.check_settled_literal_patterns();
        self.settle_open_rewrites();
        self.check_qualified_projection_obligations();
        self.drain_deferred_wire_codecs();
        if let Some(program) = program {
            self.report_unresolved_inference_holes(program);
        } else {
            self.report_body_inference_holes();
        }
        self.report_unresolved_monomorphic_sites();
        // Any remaining return constraints refer to a declaration that
        // failed inference. Their variables are local to this solver.
        self.deferred_call_returns.clear();
        self.reported_inference_vars.clear();
        self.type_def_inference_holes.clear();
        self.fn_sig_inference_holes.clear();
        self.literal_inference = super::literals::LiteralInference::default();
        self.diagnostic_sites = super::advice::DiagnosticSites {
            vector_reads: std::mem::take(&mut self.diagnostic_sites.vector_reads),
            ..Default::default()
        };
    }

    /// Discharge local inference before the writer releases its variable
    /// scope. Generic bounds and effects still receive concrete arguments
    /// at a use site, but only declaration parameters can cross that boundary.
    fn close_library_inference(&mut self, program: Option<&Program>) {
        self.settle_library_constraints(program);
        let subst = std::mem::take(&mut self.subst);
        let has_errors = !self.errors.is_empty();
        let close = |ty: &mut crate::Ty| {
            if !has_variable(ty) {
                return;
            }
            *ty = subst.resolve(ty).materialize_literal_defaults();
            if has_variable(ty) {
                debug_assert!(has_errors, "open library type {ty:?}");
                *ty = crate::Ty::Error;
            }
        };
        for ty in self
            .expr_types
            .values_mut()
            .chain(self.interpolation_display_types.values_mut())
            .chain(self.numeric_operand_coercions.values_mut())
            .chain(self.is_type_patterns.values_mut())
        {
            close(ty);
        }
        for (ty, _) in self
            .binding_types
            .values_mut()
            .chain(self.annotation_types.values_mut())
        {
            close(ty);
        }
        for ty in self
            .call_type_args
            .values_mut()
            .chain(self.record_init_type_args.values_mut())
            .chain(self.callable_value_specializations.values_mut())
            .flatten()
        {
            close(ty);
        }
        for (a, b) in self
            .builtin_result_output_type_args
            .values_mut()
            .chain(self.try_width_casts.values_mut())
        {
            close(a);
            close(b);
        }
        for (a, b, _) in self.width_casts.values_mut() {
            close(a);
            close(b);
        }
        for (_, ty) in &mut self.call_result_expectations {
            close(ty);
        }
        for ty in self.registry.generator_frame_types.values_mut().flatten() {
            close(ty);
        }
        for value in self.generator_alive_values.values_mut().flatten() {
            close(&mut value.ty);
        }
        for (_, ty) in &mut self.refused_generator_captures {
            close(ty);
        }
        for capture in self
            .closure_capture_facts
            .values_mut()
            .chain(self.generator_capture_facts.values_mut())
            .flatten()
        {
            close(&mut capture.ty);
        }
        if program.is_some() {
            for sig in self.fn_sigs.local_mut().values_mut() {
                for param in &mut sig.params {
                    close(&mut param.ty);
                }
                close(&mut sig.return_type);
            }
        }
        self.close_library_patterns(&close);
        self.close_library_obligations(&close);
        self.effect_graph.resolve_library_types(close);
        self.task_lifetimes.resolve_library_types(close);
        #[cfg(debug_assertions)]
        self.assert_library_rows(program.is_some());
    }

    #[cfg(debug_assertions)]
    fn assert_library_rows(&self, declarations: bool) {
        assert!(self.subst.is_empty());
        if declarations {
            for id in self.defs.ids() {
                assert!(
                    id.index_u32() < (1 << 31),
                    "program declaration {id:?} {} in library",
                    self.defs.path(id)
                );
            }
        }
        for id in self.binding_types.keys() {
            assert!(id.0 < (1 << 31), "program binding {id:?} in library");
        }
        for key in self
            .expr_types
            .keys()
            .chain(self.annotation_types.keys())
            .chain(self.resolved_calls.keys())
            .chain(self.call_type_args.keys())
        {
            assert!(
                key.module_idx == 0
                    || self
                        .file_span_indices
                        .module_name(key.module_idx)
                        .is_some_and(|name| name.starts_with("std.")),
                "program span {key:?} in library"
            );
        }
    }

    fn close_library_patterns(&mut self, close: &impl Fn(&mut crate::Ty)) {
        for plan in self.pending_pattern_plans.values_mut() {
            for field in &mut plan.fields {
                close(&mut field.ty);
            }
        }
        for plan in self.variant_constructor_plans.values_mut() {
            for field in &mut plan.fields {
                close(&mut field.ty);
            }
        }
        for arm in self.pending_pattern_resolutions.values_mut() {
            for binding in &mut arm.payload_bindings {
                close(&mut binding.ty);
            }
            for nested in &mut arm.payload_variant_patterns {
                Self::resolve_payload_types(nested, close);
            }
        }
    }

    fn close_library_obligations(&mut self, close: &impl Fn(&mut crate::Ty)) {
        for method in self.actor_method_dispatch.values_mut() {
            match method {
                super::ActorMethodKind::Ask { reply_ty: ty, .. }
                | super::ActorMethodKind::StreamProducer(_, ty) => close(ty),
                super::ActorMethodKind::Message { .. } => {}
            }
        }
        for miss in &mut self.library_misses {
            close(&mut miss.receiver);
        }
        self.structurally_rendered.retain(|ty| !has_variable(ty));
        for check in &mut self.deferred_bound_checks {
            close(&mut check.type_arg);
            for bound in &mut check.bounds {
                bound.args.iter_mut().for_each(close);
                for (_, ty) in &mut bound.assoc {
                    close(ty);
                }
            }
        }
        for plan in self.for_loop_plans.values_mut() {
            close(&mut plan.item_type);
            if let super::CheckedForLoopKind::Iterator(iter) = &mut plan.kind {
                close(&mut iter.cursor_type);
                for method in iter
                    .into_iter
                    .iter_mut()
                    .chain(std::iter::once(&mut iter.next))
                {
                    close(&mut method.return_type);
                    method
                        .trait_args
                        .iter_mut()
                        .chain(&mut method.impl_args)
                        .for_each(close);
                }
            }
        }
        for req in self.generic_requirements.values_mut().flatten() {
            close(&mut req.ty);
        }
        for site in &mut self.generic_fn_instantiation_sites {
            site.substitution.values_mut().for_each(close);
        }
        for fact in self.pending_lowering_facts.values_mut() {
            close(&mut fact.hashset_element_ty);
        }
        for check in self.deferred_vec_admission.values_mut() {
            close(&mut check.elem_ty);
        }
        for check in self.deferred_hashset_admission.values_mut() {
            close(&mut check.elem_ty);
        }
        for check in self.deferred_hashmap_admission.values_mut() {
            close(&mut check.key_ty);
            close(&mut check.val_ty);
        }
        for check in self.deferred_collection_value_copy.values_mut() {
            close(&mut check.val_ty);
        }
        for check in self.deferred_builtin_clone_admission.values_mut() {
            close(&mut check.receiver_ty);
        }
    }

    fn take_body(&mut self) -> Body {
        let scopes = self.scopes.take_body_rows();
        let effects = self.effect_graph.take_body_rows();
        let tasks = self.task_lifetimes.take_body_rows();
        let callbacks = self.callback_lifetimes.take_body_rows();
        let actors = self.actor_callbacks.take_body_rows();
        let instances = self.unbounded_instantiations.take_body_rows();
        let vector_reads = std::mem::take(&mut self.diagnostic_sites.vector_reads);
        let mut frames = Vec::new();
        for body in self.generator_frame_sources.keys() {
            if let Some(types) = self.registry.generator_frame_types.remove(body) {
                let count = self
                    .registry
                    .generator_frame_residents
                    .remove(body)
                    .expect("a checked generator records its resident prefix");
                frames.push((body.clone(), types, count));
            }
        }
        let rows = take_body_rows!(self;
            errors, warnings, library_misses, input_references, compile_time_values,
            expr_types, binding_types, annotation_types, interpolation_display_types,
            unrendered_assertion_operands, structurally_rendered, unbounded_stops,
            user_comparison_dispatch, arithmetic_dispatch, numeric_operand_coercions, extern_method_signatures,
            moves_after_arguments, first_stores, for_loop_plans, borrowed_element_index_reads,
            borrowed_element_option_reads, is_type_patterns, expr_type_source_modules,
            method_call_receiver_kinds, method_call_discharges_receiver, trait_qualified_calls,
            pending_offloads, pending_lowering_facts, deferred_hashmap_admission,
            deferred_collection_value_copy, deferred_hashset_admission, deferred_vec_admission,
            deferred_builtin_clone_admission, generic_requirements, generic_fn_instantiation_sites,
            method_call_rewrites, resolved_calls, width_casts, try_width_casts, actor_method_dispatch,
            actor_delivery_calls, machine_method_dispatch, tail_ok_coercions, yield_ok_coercions,
            failing_generators, result_return_coercions, field_shorthand_values, assign_target_kinds,
            assign_target_shapes, indexed_place_operations, stack_hints,
            recovery_kinds, chain_values, call_result_expectations, call_argument_slots,
            io_timeouts, call_default_arguments, spawn_argument_slots, named_argument_calls,
            argument_labels, direct_call_targets, indirect_call_candidates, expression_value_candidates,
            callable_formals, generic_trait_call_arguments, pending_callable_arguments,
            aggregate_field_candidates, loop_value_candidates, callable_return_candidates,
            callable_receiver_outputs, completion_call_edges,
            suspension_operands, children_sites, dyn_trait_coercions,
            trait_object_layouts, error_conversions, dyn_trait_method_calls, closure_capture_facts,
            generator_capture_facts, generator_frame_sources, refused_generator_captures,
            generator_alive_values, select_sources, closure_escape_facts, capture_takes, lent_payloads,
            call_graph, pending_pattern_plans, invalid_pattern_plan_spans, pattern_reads,
            lambda_actor_declarations, wasm_reject_spans, call_type_args, callable_value_specializations, record_init_type_args,
            builtin_result_output_type_args, deferred_bound_checks, pending_pattern_resolutions, variant_constructor_plans
        );
        Body(Box::new(move |client| {
            rows(client);
            client
                .diagnostic_sites
                .vector_reads
                .extend_from_slice(&vector_reads);
            for (body, types, count) in &frames {
                client
                    .registry
                    .generator_frame_types
                    .insert(body.clone(), types.clone());
                client
                    .registry
                    .generator_frame_residents
                    .insert(body.clone(), *count);
            }
            scopes(&mut client.scopes);
            effects(&mut client.effect_graph);
            tasks(&mut client.task_lifetimes);
            callbacks(&mut client.callback_lifetimes);
            actors(&mut client.actor_callbacks);
            instances(&mut client.unbounded_instantiations);
        }))
    }
}
